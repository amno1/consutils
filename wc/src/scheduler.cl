;;; scheduler.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Multi-threaded and single-threaded scheduling over file descriptors.
;;; Provides `process-fd`, `process-fd-linear`, `process-fd-mt`, and pool
;;; management.

;;; Code:

#-sbcl
(error "This file requires SBCL compiler.")

(in-package :wordcount.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %shift-prepad-3))
(defun %shift-prepad-3 (buf-sap n)
  "Shift the last up to 3 bytes of BUF-SAP[0..N) into BUF-SAP[-3..0) so a
subsequent read starting at BUF-SAP has its 3 preceding stream bytes available."
  (declare (type sb-sys:system-area-pointer buf-sap)
           (type fixnum n)
           (optimize (speed 3) (safety 1)))
  (cond
    ((>= n 3)
     (setf (sb-sys:sap-ref-8 buf-sap -3) (sb-sys:sap-ref-8 buf-sap (- n 3))
           (sb-sys:sap-ref-8 buf-sap -2) (sb-sys:sap-ref-8 buf-sap (- n 2))
           (sb-sys:sap-ref-8 buf-sap -1) (sb-sys:sap-ref-8 buf-sap (1- n))))
    ((= n 2)
     (setf (sb-sys:sap-ref-8 buf-sap -3) (sb-sys:sap-ref-8 buf-sap -1)
           (sb-sys:sap-ref-8 buf-sap -2) (sb-sys:sap-ref-8 buf-sap 0)
           (sb-sys:sap-ref-8 buf-sap -1) (sb-sys:sap-ref-8 buf-sap 1)))
    ((= n 1)
     (setf (sb-sys:sap-ref-8 buf-sap -3) (sb-sys:sap-ref-8 buf-sap -2)
           (sb-sys:sap-ref-8 buf-sap -2) (sb-sys:sap-ref-8 buf-sap -1)
           (sb-sys:sap-ref-8 buf-sap -1) (sb-sys:sap-ref-8 buf-sap 0)))))

(defun %snap-utf8-split (fd end pos buf-sap)
  "Advance POS by up to 3 UTF-8 continuation bytes (#x80..#xBF), clamped to
END."
  (declare (type fixnum fd end pos)
           (type sb-sys:system-area-pointer buf-sap)
           (optimize (speed 3) (safety 1)))
  (if (>= pos end)
      end
      (let* ((want (the fixnum (min 3 (the fixnum (- end pos)))))
             (n (the fixnum (sb-posix:pread fd buf-sap want pos))))
        (declare (type fixnum want n))
        (if (<= n 0)
            pos
            (loop with advance of-type fixnum = 0
                  while (< advance n)
                  for b of-type (unsigned-byte 8) =
                    (sb-sys:sap-ref-8 buf-sap advance)
                  while (= (logand b #xC0) #x80)
                  do (incf advance)
                  finally (return (the fixnum (+ pos advance))))))))

(declaim (inline %clear-prepad))
(defun %clear-prepad (sap)
  "Set the 3 bytes in front of SAP to zero."
  (declare (type sb-sys:system-area-pointer sap))
  (setf (sb-sys:sap-ref-8 sap -3) 0
        (sb-sys:sap-ref-8 sap -2) 0
        (sb-sys:sap-ref-8 sap -1) 0))

(defun %worker-do-range (fd start stop actual-buf-size dispatch-mask
                         char-mode implementation buf-sap
                         utf8-words-p posixly-correct)
  (declare (type fixnum fd start stop actual-buf-size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation)
           (type sb-sys:system-area-pointer buf-sap)
           (type boolean utf8-words-p posixly-correct)
           (optimize (speed 3) (safety 1))
           ;; The SAP is boxed at the full call to DISPATCH-KERNEL.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%clear-prepad buf-sap)
  (let ((t-lines 0)
        (t-words 0)
        (t-chars 0)
        (cur-in-word 0)
        (w-any 0)
        (w-first 0)
        (utf8-state 0)
        (pos start))
    (declare (type fixnum t-lines t-words t-chars pos)
             (type bit cur-in-word w-any w-first)
             (type (unsigned-byte 24) utf8-state))
    (loop while (< pos stop) do
      (let* ((want (the fixnum (min actual-buf-size
                                    (the fixnum (- stop pos)))))
             (n (the fixnum (sb-posix:pread fd buf-sap want pos))))
        (declare (type fixnum want n))
        (when (< n 0)
          (if (= (errno) sb-posix:eintr)
              (setf n 0)
              (return)))
        (when (= n 0) (return))
        (when (> n 0)
          (multiple-value-bind (l w c end-w c-any c-first end-u)
              (dispatch-kernel implementation dispatch-mask char-mode
                               buf-sap n cur-in-word utf8-state
                               utf8-words-p posixly-correct)
            (incf t-lines l)
            (incf t-words w)
            (incf t-chars c)
            (when (and (zerop w-any) (= c-any 1))
              (setf w-first c-first
                    w-any 1))
            (setf cur-in-word end-w
                  utf8-state end-u))
          (%shift-prepad-3 buf-sap n)
          (incf pos n))))
    (values t-lines t-words t-chars cur-in-word w-any w-first)))

(defun shutdown-worker-pool ()
  "Shut down all worker threads and free allocated foreign memory."
  (conslib.pool:shutdown-pool))

(defun ensure-worker-pool (nthreads chunk-size)
  "Ensure the shared worker pool has at least (1- NTHREADS) workers and
CHUNK-SIZE buffers."
  (declare (type fixnum nthreads chunk-size))
  (conslib.pool:prewarm (max 0 (1- nthreads))
                          :buffer-size (max 64 chunk-size)
                          :pad-before 64
                          :pad-after 64))

(defmacro %with-chunk-buffer ((sap size) &body body)
  "Run BODY with SAP bound to a buffer of SIZE bytes that has zeros in the
three bytes before it.  The buffer is freed afterwards."
  (let ((raw (gensym "RAW")))
    `(let* ((,raw (sb-posix:aligned-alloc 64 (round-up-64 (+ ,size 64))))
            (,sap (sb-sys:sap+ ,raw 64)))
       (declare (type sb-sys:system-area-pointer ,raw ,sap))
       (setf (sb-sys:sap-ref-8 ,sap -3) 0
             (sb-sys:sap-ref-8 ,sap -2) 0
             (sb-sys:sap-ref-8 ,sap -1) 0)
       (unwind-protect (progn ,@body)
         (sb-posix:alien-free ,raw)))))

(declaim (inline %read-chunk))
(defun %read-chunk (fd sap size)
  "Read at most SIZE bytes of FD to SAP, again if a signal interrupts it.
Return how many were read, 0 at the end, and why reading failed, if it did."
  (declare (type fixnum fd size)
           (type sb-sys:system-area-pointer sap))
  (loop for n = (the fixnum (sb-posix:posix-read fd sap size))
        when (>= n 0)
          return (values n nil)
        unless (= (errno) sb-posix:eintr)
          return (values 0 (strerror (errno)))))

(defun process-fd-linear (fd dispatch-mask char-mode implementation
                          &optional (buf-size +default-chunk-size+)
                                    (utf8-words-p nil)
                                    (posixly-correct nil))
  "Count the rest of FD in this thread.  Return the lines, words, characters
and bytes, and why reading failed, if it did."
  (declare (type fixnum fd buf-size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation)
           (type boolean utf8-words-p posixly-correct)
           ;; The SAP is boxed at the full call to DISPATCH-KERNEL.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((size (max 64 buf-size))
        (prev-in-word 0)
        (prev-utf8-state 0)
        (t-lines 0)
        (t-words 0)
        (t-chars 0)
        (t-bytes 0)
        (failure nil))
    (declare (type fixnum size t-lines t-words t-chars t-bytes)
             (type bit prev-in-word)
             (type (unsigned-byte 24) prev-utf8-state))
    (%with-chunk-buffer (sap size)
      (loop
        (multiple-value-bind (n err) (%read-chunk fd sap size)
          (declare (type fixnum n))
          (when (= n 0)
            (setf failure err)
            (return))
          (incf t-bytes n)
          (when (> dispatch-mask 0)
            (multiple-value-bind (l w c end-in-word any first end-utf8)
                (dispatch-kernel implementation dispatch-mask char-mode
                                 sap n prev-in-word prev-utf8-state
                                 utf8-words-p posixly-correct)
              (declare (ignore any first))
              (incf t-lines l)
              (incf t-words w)
              (incf t-chars c)
              (setf prev-in-word end-in-word
                    prev-utf8-state end-utf8))
            (%shift-prepad-3 sap n)))))
    (values t-lines t-words t-chars t-bytes failure)))

(defstruct (tally (:constructor make-tally
                      (lines words chars end-word any-word first-word)))
  "What one thread counted in its part of a file."
  (lines 0 :type fixnum)
  (words 0 :type fixnum)
  (chars 0 :type fixnum)
  ;; These say if the part ends in a word, if it has anything which tells
  ;; whether it is in a word, and if it starts in one.
  (end-word 0 :type bit)
  (any-word 0 :type bit)
  (first-word 0 :type bit))

(declaim (inline %thread-range))
(defun %thread-range (fd tid nthreads start-offset size buf-sap snap-p)
  "Return where the part that thread TID of NTHREADS counts starts and stops.
The part is of the SIZE bytes of FD from START-OFFSET.  If SNAP-P is true, the
limits are moved so that no character is split."
  (declare (type fixnum fd nthreads start-offset)
           (type (integer 0 4095) tid)
           (type (unsigned-byte 50) size)
           (type sb-sys:system-area-pointer buf-sap))
  (let ((end (+ start-offset size))
        (start (+ start-offset (truncate (* tid size) nthreads)))
        (stop (+ start-offset (truncate (* (1+ tid) size) nthreads))))
    (declare (type fixnum end start stop))
    (values (if (and snap-p (plusp tid))
                (%snap-utf8-split fd end start buf-sap)
                start)
            (cond ((= tid (1- nthreads)) end)
                  (snap-p (%snap-utf8-split fd end stop buf-sap))
                  (t stop)))))

(defun %sum-tallies (tallies count)
  "Return the lines, words and characters of the first COUNT of TALLIES."
  (declare (type simple-vector tallies)
           (type fixnum count))
  (loop with lines of-type fixnum = 0
        with words of-type fixnum = 0
        with chars of-type fixnum = 0
        with in-word of-type bit = 0
        for i of-type fixnum below count
        for tally = (the tally (svref tallies i))
        do (incf lines (tally-lines tally))
           ;; A word that goes on into the next part is counted only once.
           (incf words (- (tally-words tally)
                          (logand in-word (tally-first-word tally))))
           (incf chars (tally-chars tally))
           (when (= (tally-any-word tally) 1)
             (setf in-word (tally-end-word tally)))
        finally (return (values lines words chars))))

(defun process-fd-mt (fd start-offset size nthreads dispatch-mask char-mode
                      implementation
                      &optional (buf-size +default-chunk-size+)
                                (utf8-words-p nil)
                                (posixly-correct nil))
  "Count SIZE bytes of FD from START-OFFSET with NTHREADS threads.  Return the
lines, words, characters and bytes, and why counting failed, if it did."
  ;; SIZE is under a petabyte, so that a thread's share does not overflow.
  (declare (type fixnum fd start-offset nthreads buf-size)
           (type (unsigned-byte 50) size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation)
           (type boolean utf8-words-p posixly-correct))
  (sb-posix:posix-fadvise fd start-offset size 2) ;; POSIX_FADV_SEQUENTIAL
  (let ((buffer-size (max 64 buf-size))
        (snap-p (or utf8-words-p (not (null char-mode))))
        (tallies (make-array nthreads
                             :initial-element (make-tally 0 0 0 0 0 0))))
    (declare (type fixnum buffer-size))
    (flet ((count-part (tid count buf-sap)
             (declare (type (integer 0 4095) tid)
                      (type fixnum count)
                      (type sb-sys:system-area-pointer buf-sap))
             (multiple-value-bind (start stop)
                 (%thread-range fd tid count start-offset size buf-sap snap-p)
               (declare (type fixnum start stop))
               (setf (svref tallies tid)
                     (multiple-value-call #'make-tally
                       (if (< start stop)
                           (%worker-do-range fd start stop buffer-size
                                             dispatch-mask char-mode
                                             implementation buf-sap
                                             utf8-words-p posixly-correct)
                           (values 0 0 0 0 0 0)))))))
      (multiple-value-bind (count failure)
          (conslib.pool:run-parallel nthreads #'count-part
                                     :buffer-size buffer-size
                                     :pad-before 64
                                     :pad-after 64)
        (if failure
            (values 0 0 0 size failure)
            (multiple-value-bind (lines words chars)
                (%sum-tallies tallies count)
              (values lines words chars size nil)))))))



(defun %seek-quietly (fd position)
  "Move FD to POSITION; ignore a failure."
  ;; The new offset is a signed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ignore-errors (sb-posix:lseek fd position sb-posix:seek-set)))

(defun %count-bytes-only (fd cur end implementation buf-size)
  "Return the counts of FD from CUR to END when only bytes are wanted."
  ;; Offsets are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type fixnum fd)
           (type fixnum cur)
           (type fixnum end)
           (type fixnum buf-size))
  (let ((page-size 4096))
    (cond
      ((zerop (mod end page-size))
       ;; Handle /proc and /sys files and files ending at page boundary: Seek
       ;; to 1 page before EOF, then read linearly to EOF.
       (let* ((last (1- end))
              (high (- last (mod last page-size)))
              (bytes 0))
         (declare (type fixnum bytes))
         (if (< cur high)
             (progn (sb-posix:lseek fd high sb-posix:seek-set)
                    (setf bytes (- high cur)))
             (sb-posix:lseek fd cur sb-posix:seek-set))
         (multiple-value-bind (l w c b err)
             (process-fd-linear fd 0 nil implementation buf-size)
           (declare (ignore l w c))
           (when (/= fd 0)
             (%seek-quietly fd cur))
           (values 0 0 0 (the fixnum (+ bytes (the fixnum b))) err))))
      ;; Otherwise (size not a multiple of page size):
      (t
       (sb-posix:lseek fd (if (= fd 0) end cur) sb-posix:seek-set)
       (values 0 0 0 (- end cur) nil)))))

(defun %count-region (fd cur end mask char-mode implementation nthreads
                      buf-size utf8-words-p posixly-correct)
  "Count what MASK asks for of FD from CUR to END."
  ;; Offsets are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type fixnum fd)
           (type fixnum cur)
           (type fixnum end)
           (type (unsigned-byte 3) mask)
           (type fixnum nthreads)
           (type fixnum buf-size)
           (type boolean utf8-words-p posixly-correct))
  (sb-posix:lseek fd cur sb-posix:seek-set)
  (if (<= nthreads 1)
      (multiple-value-prog1
          (process-fd-linear fd mask char-mode implementation buf-size
                             utf8-words-p posixly-correct)
        (when (/= fd 0)
          (%seek-quietly fd cur)))
      (multiple-value-prog1
          (process-fd-mt fd cur (- end cur) nthreads mask char-mode
                         implementation buf-size utf8-words-p posixly-correct)
        (%seek-quietly fd (if (= fd 0) end cur)))))

(defun process-fd (fd dispatch-mask char-mode implementation nthreads
                   &optional (buf-size +default-chunk-size+)
                             (utf8-words-p nil)
                             (posixly-correct nil))
  "Process FD using single-threaded linear stream reads or multi-threaded pread
blocks. Returns (VALUES LINES WORDS CHARS BYTES ERROR)."
  (declare (type fixnum fd)
           (type fixnum nthreads)
           (type fixnum buf-size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation)
           (type boolean utf8-words-p posixly-correct))
  (let ((cur (values (ignore-errors
                      (the fixnum (sb-posix:lseek fd 0 sb-posix:seek-cur)))))
        (end (values (ignore-errors
                      (the fixnum (sb-posix:lseek fd 0 sb-posix:seek-end))))))
    (declare (type (or null fixnum) cur)
             (type (or null fixnum) end))
    (cond
      ;; Seekable regular file
      ((and cur end (>= cur 0) (> end cur))
       ;; With no dispatch mask only the bytes matter.
       (if (zerop dispatch-mask)
           (%count-bytes-only fd cur end implementation buf-size)
           (%count-region fd cur end dispatch-mask char-mode implementation
                          nthreads buf-size utf8-words-p posixly-correct)))
      ;; Empty file or already at EOF
      ((and cur end (>= cur 0) (= cur end)) (values 0 0 0 0 nil))
      ;; Non-seekable stream (stdin, pipes, sockets)
      (t (process-fd-linear fd dispatch-mask char-mode implementation
                            buf-size utf8-words-p posixly-correct)))))

;;; scheduler.cl ends here
