;;; scheduler.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Formatting one large regular file on several threads.
;;;
;;; The file is cut into chunks.  Worker threads take chunks in order
;;; (an atomic counter), read them with pread(2), format them into a
;;; private buffer, and write the result to the output when it is that
;;; chunk's turn.  Everything that makes formatting a sequential
;;; process is handled without any thread having to wait for the
;;; formatting of an earlier chunk:
;;;
;;;   * The line-state at the start of a chunk (cat.c's `newlines') is a
;;;     function of the three bytes before it, which the worker reads
;;;     together with the chunk (ENTRY-STATE).
;;;
;;;   * A trailing CR needs to know the next byte: the worker reads one
;;;     byte past the chunk.
;;;
;;;   * The number of the first line in a chunk is the sum of the line
;;;     numbers consumed by the chunks before it.  That is a cheap SIMD
;;;     count (COUNT-NUMBERED) that a worker runs over its chunk first;
;;;     it then publishes the running total for the next chunk and goes
;;;     on to the slower formatting.  Only the tiny hand-over of the
;;;     total is sequential.
;;;
;;; So the expensive part -- formatting -- runs in parallel, while the
;;; output stays in file order.  Writing is serialised by the turn
;;; counter, which also bounds how far ahead the workers can run.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (pjob (:copier nil))
    (fd 0 :type fixnum)
    (out-fd 1 :type fixnum)
    (start 0 :type fixnum)                ; region of the file to format
    (end 0 :type fixnum)
    (chunk 0 :type fixnum)
    (nchunks 0 :type fixnum)
    (proto nil :type (or null fmt))       ; options and tables; workers clone it
    (entry-newlines 0 :type fixnum)       ; state at START
    (entry-cr nil :type boolean)
    (entry-line 0 :type fixnum)
    (mutex (sb-thread:make-mutex :name "cat-job"))
    (queue (sb-thread:make-waitqueue))
    (next-chunk 0 :type sb-ext:word)
    ;; first line number minus one, per chunk
    (bases #() :type simple-vector)
    (turn 0 :type fixnum)                 ; chunk allowed to write next
    (aborted nil)
    (failure nil)                         ; (kind . errno)
    (last-newlines 0 :type fixnum)
    (last-cr nil)))

(defun pjob-fail (job kind errno)
  (sb-thread:with-mutex ((pjob-mutex job))
    (unless (pjob-aborted job)
      (setf (pjob-failure job) (cons kind errno)
            (pjob-aborted job) t))
    (sb-thread:condition-broadcast (pjob-queue job))))

(defmacro pjob-wait-until (job test)
  "Block until TEST (evaluated with the job's mutex held) is true or the
   job has been aborted.  Returns true if TEST holds."
  `(sb-thread:with-mutex ((pjob-mutex ,job))
     (loop
       (cond (,test (return t))
             ((pjob-aborted ,job) (return nil))
             (t (sb-thread:condition-wait (pjob-queue ,job)
                                          (pjob-mutex ,job)))))))

(defun %virtual-window (state)
  "The last three bytes of a stream in line-state STATE, as three
   booleans (newline-p) latest first."
  (ecase state
    (-1 (values nil nil nil))
    (0 (values t nil nil))
    (1 (values t t nil))
    (2 (values t t t))))

(defun %read-chunk (job in k)
  "Read chunk K of JOB, with the bytes around it, to IN.

Returns its length, the byte after it or -1 and how many bytes before it there
are, or NIL when reading failed."
  (declare (type pjob job)
           (type sb-sys:system-area-pointer in)
           (type fixnum k))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((start (pjob-start job))
         (end (pjob-end job))
         (off (+ start (* k (pjob-chunk job))))
         (len (min (pjob-chunk job) (- end off)))
         (nback (min 3 (- off start)))
         (more-p (< (+ off len) end))
         (want (+ nback len (if more-p 1 0))))
    (declare (type fixnum start end off len nback want))
    ;; Read look-behind bytes, the chunk and the byte after it in one go.
    (multiple-value-bind (got err)
        (full-pread (pjob-fd job) (sb-sys:sap+ in (- nback)) want
                    (- off nback))
      (declare (type fixnum got))
      (if err
          (progn (pjob-fail job :read err)
                 nil)
          ;; The file may have shrunk under us; work with what there is.
          (let* ((have (max 0 (- got nback)))
                 (len (min len have)))
            (declare (type fixnum have len))
            (values len
                    (if (and more-p (> have len))
                        (sb-sys:sap-ref-8 in len)
                        -1)
                    nback))))))

(defun %entry-newlines-before (job in nback)
  "Return whether each of the three bytes before a chunk was a newline."
  (declare (type pjob job)
           (type sb-sys:system-area-pointer in)
           (type fixnum nback))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (v1 v2 v3)
      (%virtual-window (pjob-entry-newlines job))
    (flet ((before (j)
             (if (<= j nback)
                 (= (sb-sys:sap-ref-8 in (- j)) 10)
                 (ecase (- j nback) (1 v1) (2 v2) (3 v3)))))
      (values (before 1) (before 2) (before 3)))))

(defun %claim-line-numbers (job fmt in len k b1 b2)
  "Pass 1: take the line numbers of chunk K and pass the total on.

B1 and B2 say whether the two bytes before it were newlines.  Returns false
when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum len)
           (type fixnum k))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((count (count-numbered in len (if b1 1 0) (if b2 1 0)
                               :squeeze (fmt-squeeze fmt)
                               :nonblank (fmt-nonblank fmt)
                               :implementation (fmt-implementation fmt)))
        (bases (pjob-bases job)))
    (declare (type fixnum count))
    ;; Wait for the number of lines before this chunk.
    (when (pjob-wait-until job (>= (the fixnum (svref bases k)) 0))
      (let ((base (svref bases k)))
        (declare (type fixnum base))
        (sb-thread:with-mutex ((pjob-mutex job))
          (setf (svref bases (1+ k)) (+ base count))
          (sb-thread:condition-broadcast (pjob-queue job)))
        (line-counter-set (fmt-counter fmt) base)
        t))))

(defun %format-and-write (job fmt in len lookahead k)
  "Pass 2: format chunk K and write it when it is its turn.

Returns false when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum len)
           (type fixnum lookahead)
           (type fixnum k))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with have-turn = nil
        with pos of-type fixnum = 0
        while (< pos len)
        do (setf pos (format-block fmt in pos len lookahead))
           (when (> (fmt-out-len fmt) 0)
             (unless have-turn
               (unless (pjob-wait-until job (= (pjob-turn job) k))
                 (return nil))
               (setf have-turn t))
             (let ((err (fmt-flush fmt (pjob-out-fd job))))
               (when err
                 (pjob-fail job :write err)
                 (return nil))))
        finally (return t)))

(defun %pass-turn (job fmt k)
  "Let the chunk after K write; return false when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type fixnum k))
  ;; Counters are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-thread:with-mutex ((pjob-mutex job))
    ;; Only the turn counter, not the buffer, orders output: a chunk that
    ;; produced nothing still has to pass the turn on, but must wait for its
    ;; own first.
    (loop until (or (= (pjob-turn job) k) (pjob-aborted job))
          do (sb-thread:condition-wait (pjob-queue job) (pjob-mutex job)))
    (unless (pjob-aborted job)
      (when (= k (1- (pjob-nchunks job)))
        (setf (pjob-last-newlines job) (fmt-newlines fmt)
              (pjob-last-cr job) (fmt-pending-cr fmt)))
      (setf (pjob-turn job) (1+ k))
      (sb-thread:condition-broadcast (pjob-queue job))
      t)))

(defun pjob-process-chunk (job fmt in k)
  "Format chunk K.  Returns NIL, or true when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type fixnum k)
           (type sb-sys:system-area-pointer in))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (len lookahead nback) (%read-chunk job in k)
    (if (not len)
        t
        ;; State at the start of the chunk, from the bytes before it.
        (multiple-value-bind (b1 b2 b3) (%entry-newlines-before job in nback)
          (let ((newlines (entry-state b1 b2 b3)))
            (declare (type fixnum newlines))
            (cond
              ((and (fmt-number fmt)
                    (not (%claim-line-numbers job fmt in len k b1 b2)))
               t)
              (t
               (setf (fmt-newlines fmt)
                     (if (fmt-need-newlines-p fmt) newlines -1)
                     (fmt-pending-cr fmt) (and (zerop k) (pjob-entry-cr job))
                     (fmt-out-len fmt) 0)
               (not (and (%format-and-write job fmt in len lookahead k)
                         (%pass-turn job fmt k))))))))))

(defun pjob-worker (job tid in)
  (declare (type pjob job) (type fixnum tid)
           (type sb-sys:system-area-pointer in)
           (ignore tid))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fmt (fmt-clone (pjob-proto job))))
    (unwind-protect
         (handler-case
             (loop
               (let ((k (sb-ext:atomic-incf (pjob-next-chunk job))))
                 (when (or (>= k (pjob-nchunks job)) (pjob-aborted job))
                   (return))
                 (when (pjob-process-chunk job fmt in k)
                   (return))))
           (error (e)
             (declare (ignore e))
             (pjob-fail job :read sb-posix:eio)))
      (free-fmt fmt))))

(defun format-file-parallel (fmt fd out-fd start end chunk threads)
  "Format bytes [START, END) of the regular file FD onto OUT-FD with up
   to THREADS threads, continuing the state in FMT (which holds the
   state at START and is updated to the state at END).  Returns NIL, or
   :READ / :WRITE and an errno."
  (declare (type fmt fmt) (type fixnum fd out-fd start end chunk threads))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((nchunks (ceiling (- end start) chunk))
         (nthreads (min threads nchunks))
         (job (make-pjob :fd fd :out-fd out-fd :start start :end end
                         :chunk chunk :nchunks nchunks
                         :proto fmt
                         :entry-newlines (fmt-newlines fmt)
                         :entry-cr (fmt-pending-cr fmt)
                         :bases (make-array (1+ nchunks) :initial-element -1)))
         (counter-value (line-counter-value (fmt-counter fmt))))
    (setf (svref (pjob-bases job) 0) counter-value)
    (multiple-value-bind (actual worker-err)
        (consutils.pool:run-parallel
         nthreads
         (lambda (tid actual-n buf-sap)
           (declare (type fixnum tid actual-n)
                    (type sb-sys:system-area-pointer buf-sap)
                    (ignore actual-n))
           (pjob-worker job tid buf-sap))
         :buffer-size (+ chunk 16)
         :pad-before 64
         :pad-after 64)
      (declare (ignore actual))
      (when (and worker-err (null (pjob-failure job)))
        (pjob-fail job :read sb-posix:eio)))
    (cond ((pjob-failure job)
           (values (car (pjob-failure job)) (cdr (pjob-failure job))))
          (t
           (setf (fmt-newlines fmt) (pjob-last-newlines job)
                 (fmt-pending-cr fmt) (pjob-last-cr job))
           (when (fmt-number fmt)
             (line-counter-set (fmt-counter fmt)
                               (svref (pjob-bases job) nchunks)))
           nil))))

;;; scheduler.cl ends here
