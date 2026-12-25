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

(defconstant +worker-spill-limit+ (* 16 1024 1024)
  "Maximum bytes a worker buffers locally across segments before taking its
   write turn.")

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (pjob (:copier nil))
    (fd 0 :type fixnum)
    (out-fd 1 :type fixnum)
    (start 0 :type fixnum)                ; region of the file to format
    (end 0 :type fixnum)
    (chunk 0 :type fixnum)
    (in-stride 0 :type fixnum)
    (out-cap 0 :type fixnum)
    (nchunks 0 :type fixnum)
    ;; options and tables; workers clone it
    (proto nil :type (or null fmt))
    (entry-newlines 0 :type fixnum)       ; state at START
    (entry-cr nil :type boolean)
    (mutex (sb-thread:make-mutex :name "cat-job"))
    (bases-queue (sb-thread:make-waitqueue))
    (turn-queue (sb-thread:make-waitqueue))
    (next-chunk 0 :type sb-ext:word)
    ;; bounded ring buffer of (first line number - 1) per chunk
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
    (sb-thread:condition-broadcast (pjob-bases-queue job))
    (sb-thread:condition-broadcast (pjob-turn-queue job))))

(defmacro pjob-wait-until (job queue test)
  "Block on QUEUE until TEST (evaluated with the job's mutex held) is true or
   the job has been aborted.  Returns true iff TEST holds and JOB is not
   aborted."
  `(sb-thread:with-mutex ((pjob-mutex ,job))
     (loop
       (cond ((pjob-aborted ,job) (return nil))
             (,test (return t))
             (t (sb-thread:condition-wait ,queue (pjob-mutex ,job)))))))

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
          ;; If fewer than NBACK bytes were read, the end of the look-behind
          ;; window [in - nback, in - 1] was never filled (and HAVE = 0,
          ;; LEN = 0).
          (let* ((have (max 0 (- got nback)))
                 (len (min len have)))
            (declare (type fixnum have len))
            (values len
                    (if (and more-p (> have len))
                        (sb-sys:sap-ref-8 in len)
                        -1)
                    (if (< got nback) 0 nback)))))))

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

B1 and B2 say whether the two bytes before it were newlines.  Returns the base
line number, or NIL when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum len)
           (type fixnum k))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((count (if (zerop len)
                    0
                    (%count-numbered (fmt-implementation fmt)
                                     in len (if b1 1 0) (if b2 1 0)
                                     (fmt-squeeze fmt) (fmt-nonblank fmt))))
         (bases (pjob-bases job))
         (window (length bases))
         (k-slot (mod k window))
         (next-slot (mod (1+ k) window))
         (base 0))
    (declare (type fixnum count window k-slot next-slot base))
    ;; Wait for the number of lines before this chunk; bounded ring wrap-around
    ;; cannot overtake TURN because at most NTHREADS < WINDOW chunks run at
    ;; once.
    (sb-thread:with-mutex ((pjob-mutex job))
      (loop
        (cond ((pjob-aborted job)
               (return-from %claim-line-numbers nil))
              ((>= (the fixnum (svref bases k-slot)) 0)
               (assert (< (- (1+ k) (pjob-turn job)) window))
               (setf base (the fixnum (svref bases k-slot))
                     (svref bases k-slot) -1
                     (svref bases next-slot) (+ base count))
               (sb-thread:condition-broadcast (pjob-bases-queue job))
               (return))
              (t
               (sb-thread:condition-wait (pjob-bases-queue job)
                                         (pjob-mutex job))))))
    (line-counter-set (fmt-counter fmt) base)
    base))

(defstruct (spill (:copier nil))
  "What a worker holds back while it waits for its turn to write: whether it
has the turn, and the formatted segments (newest first) with their total size."
  (have-turn nil :type boolean)
  (segments nil :type list)
  (bytes 0 :type fixnum))

(defun %reset-for-pending-cr (job fmt spill chunk-base)
  "An earlier chunk ended at EOF with a trailing CR and the file grew again
before this one was read.  Throw away what SPILL holds and the output of FMT,
and set FMT up to format from the start with the carried CR, so that CR+LF
comes out as ^M$.  CHUNK-BASE is the line number the chunk starts at."
  (declare (type pjob job)
           (type fmt fmt)
           (type spill spill)
           (type fixnum chunk-base))
  (setf (pjob-last-cr job) nil
        (spill-segments spill) nil
        (spill-bytes spill) 0
        (fmt-newlines fmt)
        (if (fmt-need-newlines-p fmt) (pjob-last-newlines job) -1)
        (fmt-pending-cr fmt) t
        (fmt-out-len fmt) 0)
  (when (fmt-number fmt)
    (line-counter-set (fmt-counter fmt) chunk-base)))

(defun %acquire-turn (job fmt spill k chunk-base)
  "Wait until chunk K may write, unless SPILL says it already may.  Returns
NIL when the job was aborted, :REFORMAT when the chunk has to be formatted again
from its start (see %RESET-FOR-PENDING-CR), and T otherwise."
  (declare (type pjob job)
           (type fmt fmt)
           (type spill spill)
           (type fixnum k chunk-base))
  (unless (spill-have-turn spill)
    (unless (pjob-wait-until job (pjob-turn-queue job)
                             (= (pjob-turn job) k))
      (return-from %acquire-turn nil))
    (setf (spill-have-turn spill) t)
    (when (and (> k 0) (pjob-last-cr job))
      (%reset-for-pending-cr job fmt spill chunk-base)
      (return-from %acquire-turn :reformat)))
  t)

(defun %flush-spill (job spill)
  "Write the segments SPILL holds, oldest first.  Returns false when the job
was aborted by a failed write."
  (declare (type pjob job)
           (type spill spill))
  ;; The vector is passed on to the write as a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (dolist (seg (nreverse (spill-segments spill)))
    (declare (type (simple-array (unsigned-byte 8) (*)) seg))
    (let ((err (sb-sys:with-pinned-objects (seg)
                 (full-write (pjob-out-fd job)
                             (sb-sys:vector-sap seg)
                             (length seg)))))
      (when err
        (pjob-fail job :write err)
        (return-from %flush-spill nil))))
  (setf (spill-segments spill) nil
        (spill-bytes spill) 0)
  t)

(declaim (inline %spill-room-p))
(defun %spill-room-p (spill out-len more-p)
  "True when OUT-LEN more bytes may be held back in SPILL: when the worker does
not have the turn yet, MORE-P says there is more input, and the limit holds."
  (declare (type spill spill)
           (type fixnum out-len))
  (and more-p
       (not (spill-have-turn spill))
       (<= (+ (spill-bytes spill) out-len) +worker-spill-limit+)))

(defun %spill-output (fmt spill out-len)
  "Move the OUT-LEN bytes FMT has formatted into a new segment of SPILL."
  (declare (type fmt fmt)
           (type spill spill)
           (type fixnum out-len))
  (let ((seg (make-array out-len :element-type '(unsigned-byte 8))))
    (sb-kernel:copy-ub8-from-system-area (fmt-out fmt) 0 seg 0 out-len)
    (push seg (spill-segments spill))
    (incf (spill-bytes spill) out-len)
    (setf (fmt-out-len fmt) 0)))

(defun %write-output (job fmt spill k chunk-base)
  "Wait for the turn of chunk K, and write what SPILL holds and then what FMT
has formatted.  Returns NIL when the job was aborted, :REFORMAT when the chunk
has to be formatted again, and T otherwise."
  (declare (type pjob job)
           (type fmt fmt)
           (type spill spill)
           (type fixnum k chunk-base))
  (let ((status (%acquire-turn job fmt spill k chunk-base)))
    (cond
      ((not (eq status t)) status)
      ((not (%flush-spill job spill)) nil)
      (t
       (let ((err (fmt-flush fmt (pjob-out-fd job))))
         (cond
           (err
            (pjob-fail job :write err)
            nil)
           (t t)))))))

(defun %reformat-and-write (job fmt in len lookahead)
  "Format the chunk again from its start, and write each block as it is done.
Returns false when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum len lookahead))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with pos of-type fixnum = 0
        while (< pos len)
        do (setf pos (format-block fmt in pos len lookahead))
           (let ((err (fmt-flush fmt (pjob-out-fd job))))
             (when err
               (pjob-fail job :write err)
               (return nil)))
        finally (return t)))

(defun %write-held-back (job fmt in len lookahead k chunk-base spill)
  "Write what SPILL still holds when the whole chunk has been formatted.
Returns false when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum len lookahead k chunk-base)
           (type spill spill))
  ;; Chunks are processed through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((status (%acquire-turn job fmt spill k chunk-base)))
    (cond
      ((null status) nil)
      ((eq status :reformat)
       (%reformat-and-write job fmt in len lookahead))
      (t (%flush-spill job spill)))))

(defun %format-and-write (job fmt in len lookahead k chunk-base)
  "Pass 2: format chunk K and write it when it is its turn.
   Returns (VALUES OK HAVE-TURN)."
  (declare (type pjob job)
           (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum len lookahead k chunk-base)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((spill (make-spill))
        (pos 0))
    (declare (dynamic-extent spill)
             (type fixnum pos))
    (loop while (< pos len)
          do (when (pjob-aborted job)
               (return-from %format-and-write (values nil nil)))
             (setf pos (format-block fmt in pos len lookahead))
             (let ((out-len (fmt-out-len fmt)))
               (declare (type fixnum out-len))
               (when (> out-len 0)
                 (if (%spill-room-p spill out-len (< pos len))
                     (%spill-output fmt spill out-len)
                     (let ((status (%write-output job fmt spill k chunk-base)))
                       (cond
                         ((null status)
                          (return-from %format-and-write (values nil nil)))
                         ((eq status :reformat)
                          (setf pos 0))))))))
    (when (or (spill-segments spill)
              (and (not (spill-have-turn spill))
                   (> k 0)
                   (fmt-cr-event-p fmt)))
      (unless (%write-held-back job fmt in len lookahead k chunk-base spill)
        (return-from %format-and-write (values nil nil))))
    (values t (spill-have-turn spill))))

(defun %pass-turn (job fmt k len &optional have-turn)
  "Let the chunk after K write; return false when the job was aborted."
  (declare (type pjob job)
           (type fmt fmt)
           (type fixnum k len)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-thread:with-mutex ((pjob-mutex job))
    (unless have-turn
      (loop until (or (= (pjob-turn job) k) (pjob-aborted job))
            do (sb-thread:condition-wait (pjob-turn-queue job)
                                         (pjob-mutex job))))
    (unless (pjob-aborted job)
      (when (> len 0)
        (setf (pjob-last-newlines job) (fmt-newlines fmt)
              (pjob-last-cr job) (fmt-pending-cr fmt)))
      (setf (pjob-turn job) (1+ k))
      (sb-thread:condition-broadcast (pjob-turn-queue job))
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
        (cond
          ((zerop len)
           (if (and (fmt-number fmt)
                    (not (%claim-line-numbers job fmt in 0 k nil nil)))
               t
               (not (%pass-turn job fmt k 0 nil))))
          (t
           ;; State at the start of the chunk, from the bytes before it.
           (multiple-value-bind (b1 b2 b3)
               (%entry-newlines-before job in nback)
             (let* ((newlines (entry-state b1 b2 b3))
                    (chunk-base (if (fmt-number fmt)
                                    (%claim-line-numbers job fmt in len k b1
                                                         b2)
                                    0)))
               (declare (type fixnum newlines))
               (cond
                 ((null chunk-base)
                  t)
                 (t
                  (setf (fmt-newlines fmt)
                        (if (fmt-need-newlines-p fmt) newlines -1)
                        (fmt-pending-cr fmt)
                        (and (zerop k) (pjob-entry-cr job))
                        (fmt-out-len fmt) 0)
                  (multiple-value-bind (ok have-turn)
                      (%format-and-write job fmt in len lookahead k chunk-base)
                    (not (and ok
                              (%pass-turn job fmt k len have-turn)))))))))))))

(defun %worker-out-cap (chunk)
  "Size a worker's output buffer to fit a full formatted chunk in the common
   case while bounding per-worker memory for huge chunk sizes."
  (declare (type (integer 1 #.+max-chunk-size+) chunk)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (max (* 256 1024)
       (min (* 8 1024 1024)
            (+ (* 5 chunk) (* 2 +out-headroom+)))))

(defun pjob-worker (job tid buf-sap)
  (declare (type pjob job) (type fixnum tid)
           (type sb-sys:system-area-pointer buf-sap)
           (ignore tid)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fmt nil)
        (done nil))
    (unwind-protect
         (handler-case
             (let ((out-sap (sb-sys:sap+ buf-sap (pjob-in-stride job))))
               (setf fmt (fmt-clone-borrowed (pjob-proto job)
                                             out-sap
                                             (pjob-out-cap job)))
               (loop
                 (let ((k (sb-ext:atomic-incf (pjob-next-chunk job))))
                   (when (or (>= k (pjob-nchunks job)) (pjob-aborted job))
                     (return))
                   (when (pjob-process-chunk job fmt buf-sap k)
                     (return))))
               (setf done t))
           (storage-condition (e)
             (declare (ignore e))
             (pjob-fail job :read sb-posix:enomem)
             (setf done t))
           (error (e)
             (declare (ignore e))
             (pjob-fail job :read sb-posix:eio)
             (setf done t)))
      (unless done
        (pjob-fail job :read sb-posix:eio))
      (when fmt
        (free-fmt fmt)))))

(defun format-file-parallel (fmt fd out-fd start end chunk threads)
  "Format bytes [START, END) of the regular file FD onto OUT-FD with up
   to THREADS threads, continuing the state in FMT. Returns NIL, or
   :READ / :WRITE and an errno."
  (declare (type fmt fmt) (type fixnum fd out-fd start end chunk threads)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (>= start end)
    (return-from format-file-parallel nil))
  (let ((err (fmt-flush fmt out-fd)))
    (when err
      (return-from format-file-parallel (values :write err))))
  (let* ((nchunks (ceiling (- end start) chunk))
         (nthreads (min threads nchunks))
         (nbases (if (fmt-number fmt)
                     (min (1+ nchunks) (max 16 (* 4 nthreads)))
                     0))
         (in-stride (logandc2 (+ chunk +buffer-back-slack+ 63) 63))
         (out-cap (%worker-out-cap chunk))
         (job (make-pjob :fd fd :out-fd out-fd :start start :end end
                         :chunk chunk :nchunks nchunks
                         :in-stride in-stride :out-cap out-cap
                         :proto fmt
                         :entry-newlines (fmt-newlines fmt)
                         :entry-cr (fmt-pending-cr fmt)
                         :last-newlines (fmt-newlines fmt)
                         :last-cr (fmt-pending-cr fmt)
                         :bases (make-array nbases :initial-element -1))))
    (when (fmt-number fmt)
      (setf (svref (pjob-bases job) 0)
            (line-counter-value (fmt-counter fmt))))
    (multiple-value-bind (actual worker-err)
        (conslib.pool:run-parallel
         nthreads
         (lambda (tid actual-n buf-sap)
           (declare (type fixnum tid actual-n)
                    (type sb-sys:system-area-pointer buf-sap)
                    (ignore actual-n))
           (pjob-worker job tid buf-sap))
         :buffer-size (+ in-stride out-cap +buffer-back-slack+)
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
                               (svref (pjob-bases job) (mod nchunks nbases))))
           nil))))

;;; scheduler.cl ends here
