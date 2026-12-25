;;; copy.cl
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

;;; The copy loops, after tee.c's tee_files.  Output 0 is standard
;;; output, outputs 1..NFILES are the files.  An output that fails is
;;; dropped (FAIL-OUTPUT) and the others carry on.
;;;
;;; Two loops:
;;;
;;;   COPY-READ-WRITE   read(2) a buffer, write(2) it to every output.
;;;                     What tee.c does.
;;;
;;;   COPY-SPLICE       no user-space copy at all.  Per round:
;;;                       splice  stdin  -> main pipe       (N bytes)
;;;                       tee(2)  main pipe -> pipe of file K   (each file)
;;;                       splice  main pipe -> standard output
;;;                       splice  pipe of file K -> file K      (each file)
;;;                     Only page references move.  The structure is the
;;;                     one InstantTee uses; unlike InstantTee it checks
;;;                     how much each call moved, keeps the pipes at 1 MiB,
;;;                     and falls back to read/write for an output that
;;;                     will not take splice, so nothing is lost.  stdin
;;;                     can be anything splice reads from: a pipe or a
;;;                     regular file.

;;; Code:

(in-package :tee.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +buffer-size+ (* 128 1024))
(defconstant +pipe-size+ (* 1024 1024))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (job (:copier nil))
    (names #() :type simple-vector)       ; [0] is "standard output"
    (fds #() :type simple-vector)         ; -1 once an output is dropped
    (pollable #() :type simple-vector)    ; output is a pipe (for iopoll)
    (drain-modes #() :type simple-vector) ; :splice or :rw, per output
    (pipes #() :type simple-vector)       ; (read . write) pipe per file output
    (nfiles 0 :type fixnum)
    (live 0 :type fixnum)                 ; outputs still open
    (first-out 0 :type fixnum)
    (ok t)
    (policy :sigpipe)
    (pipe-check nil)
    (buffer (null-sap) :type sb-sys:system-area-pointer)
    (devnull -1 :type fixnum)))

(defun next-live-output (job idx)
  (declare (type fixnum idx))
  "Index of the first live output after IDX, or -1."
  (loop for i from (1+ idx) to (job-nfiles job)
        when (>= (the fixnum (svref (job-fds job) i)) 0)
          do (return i)
        finally (return -1)))

(defun %job-buffer (job)
  "The buffer of the thread that runs JOB, made when first needed: splicing
alone never needs it."
  ;; The address is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (zerop (sb-sys:sap-int (job-buffer job)))
    (setf (job-buffer job) (alloc-pages +buffer-size+)))
  (job-buffer job))

(defun fail-output (job i errno)
  "Drop output I after a write failure with ERRNO, reporting it if the
   policy says so.  In the exit modes a reported failure ends the
   program (THROW to TEE-EXIT)."
  (declare (type fixnum i))
  ;; The descriptor goes to the syscall wrapper boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((policy (job-policy job))
         (fail (reportable-error-p errno policy)))
    (when fail
      (diag "~a: ~a" (quote-name (svref (job-names job) i)) (strerror errno))
      (setf (job-ok job) nil)
      (when (or (eq policy :exit) (eq policy :exit-nopipe))
        (throw 'tee-exit 1)))
    ;; Standard output is not ours to close.
    (when (plusp i)
      (ignore-errors (sb-posix:close (svref (job-fds job) i))))
    (setf (svref (job-fds job) i) -1)
    (decf (job-live job))
    (when (= i (job-first-out job))
      (setf (job-first-out job) (next-live-output job i)))
    fail))

(defun poll-first-output (job)
  "Before blocking on input, notice that the first output has become a
   broken pipe (tee.c's pipe_check).  Returns true if an output was
   dropped, so the caller should start the round again."
  (let ((first (job-first-out job)))
    (when (and (job-pipe-check job) (>= first 0)
               (svref (job-pollable job) first))
      (case (iopoll 0 (svref (job-fds job) first))
        (:broken-output
         (fail-output job first sb-posix:epipe)
         t)
        (:error
         (diag "iopoll error: ~a" (strerror (errno)))
         (setf (job-ok job) nil)
         nil)))))


;;; read/write

(defun copy-read-write (job)
  "Returns NIL at end of input, or (VALUES :READ-ERROR ERRNO)."
  ;; Buffers and pipes are raw pointers and descriptors handed to the syscall
  ;; wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with buf = (%job-buffer job)
        with fds = (job-fds job)
        while (> (job-live job) 0)
        do (unless (poll-first-output job)
             (let ((n (%read 0 buf +buffer-size+)))
               (cond
                 ((> n 0)
                  (dotimes (i (1+ (job-nfiles job)))
                    (let ((fd (svref fds i)))
                      (when (>= fd 0)
                        (let ((e (write-wait fd buf n)))
                          (when e (fail-output job i e)))))))
                 ((= n 0) (return nil))
                 ((= (errno) sb-posix:eintr))
                 (t (return (values :read-error (errno)))))))))


;;; splice

(defun drain-to-output (job i rd n buf)
  "Move N bytes from the pipe read end RD to output I.  Uses splice
   unless that output has been found not to take it, then read/write.
   Returns NIL, or after a failure its errno and the bytes still in the pipe."
  ;; Buffers and pipes are raw pointers and descriptors handed to the syscall
  ;; wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with fd = (svref (job-fds job) i)
        with modes = (job-drain-modes job)
        while (> n 0)
        do (if (eq (svref modes i) :splice)
               (let ((m (%splice rd (null-sap) fd (null-sap) n 0)))
                 (cond ((> m 0) (decf n m))
                       ((and (< m 0) (= (errno) sb-posix:eintr)))
                       (t (setf (svref modes i) :rw))))
               (let* ((own (or buf (%job-buffer job)))
                      (r (%read rd own (min n +buffer-size+))))
                 (cond ((> r 0)
                        (let ((e (write-wait fd own r)))
                          (when e
                            (return-from drain-to-output (values e (- n r)))))
                        (decf n r))
                       ((and (< r 0) (= (errno) sb-posix:eintr)))
                       (t
                        (return-from drain-to-output
                          (values (if (< r 0) (errno) sb-posix:eio) n))))))
        finally (return nil)))

(defun discard-from-pipe (job rd n)
  "Throw away N bytes of the pipe RD (standard output is gone)."
  ;; Buffers and pipes are raw pointers and descriptors handed to the syscall
  ;; wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (< (job-devnull job) 0)
    (setf (job-devnull job)
          (handler-case
              (sb-posix:open "/dev/null" sb-posix:o-wronly)
            (error () -1))))
  (loop while (> n 0)
        do (let ((m (if (>= (job-devnull job) 0)
                        (%splice rd (null-sap) (job-devnull job) (null-sap) n
                                 0)
                        -1)))
             (cond ((> m 0) (decf n m))
                   ((and (< m 0) (= (errno) sb-posix:eintr)))
                   (t
                    (let ((r (%read rd (%job-buffer job)
                                    (min n +buffer-size+))))
                      (cond ((> r 0) (decf n r))
                            ((and (< r 0) (= (errno) sb-posix:eintr)))
                            (t (return)))))))))

;;; One thread per file output from the shared consutils worker pool.  The
;;; drains of a round (pipe -> file) are independent of each other and of the
;;; one into standard output, and writing to the page cache is a copy that
;;; scales across cores, so after the first few megabytes (a short stream is
;;; not worth leasing workers) active file outputs lease workers from the
;;; shared pool.

(defconstant +threads-after-rounds+ 4
  "Rounds (up to 1 MiB each) done sequentially before leasing pool threads.")

(defstruct (splicer (:copier nil) (:constructor make-splicer (job)))
  (job nil :type job :read-only t)
  (main-r -1 :type fixnum)              ; main pipe
  (main-w -1 :type fixnum)
  (limit 0 :type fixnum)                ; most bytes moved per round
  (created '() :type list)              ; every pipe descriptor to close
  (lease nil)                           ; pool workers, once the stream is long
  (in-flight nil :type boolean)         ; whether pooled drains are running
  (assigned nil)                        ; worker index per output, or NIL
  (results nil))                        ; errno per pooled drain, or NIL

(declaim (inline output-live-p output-pipe-r output-pipe-w assigned-worker))

(defun output-live-p (job i)
  "True while output I of JOB has not been dropped."
  (>= (the fixnum (svref (job-fds job) i)) 0))

(defun output-pipe-r (job i)
  "Read end of the pipe feeding output I of JOB."
  (car (svref (job-pipes job) i)))

(defun output-pipe-w (job i)
  "Write end of the pipe feeding output I of JOB."
  (cdr (svref (job-pipes job) i)))

(defun assigned-worker (s i)
  "Worker index draining output I of splicer S, or NIL."
  (let ((assigned (splicer-assigned s)))
    (and assigned (svref assigned i))))

(defun new-pipe (s)
  "A pipe owned by splicer S, as the values read end and write end."
  (multiple-value-bind (r w) (sb-posix:pipe)
    (push r (splicer-created s))
    (push w (splicer-created s))
    (values r w)))

(defun grow-pipe (fd)
  "Enlarge the pipe FD and return its size."
  (set-pipe-size fd +pipe-size+ :fallback 65536))

(defun open-splice-pipes (s)
  "Create the main pipe and one per live file output of splicer S.
   NIL if that fails."
  ;; Pipe descriptors and sizes come back boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (let ((job (splicer-job s))
            (main-size 0))
        (declare (type fixnum main-size))
        (multiple-value-bind (r w) (new-pipe s)
          (setf main-size (grow-pipe w)
                (splicer-main-r s) r
                (splicer-main-w s) w
                (splicer-limit s) main-size))
        (loop for i from 1 to (job-nfiles job)
              when (output-live-p job i)
                do (multiple-value-bind (r w) (new-pipe s)
                     (setf (splicer-limit s)
                           (min (splicer-limit s) (grow-pipe w))
                           (svref (job-pipes job) i) (cons r w))))
        ;; Shrink main to the smallest file pipe so tee(2) cannot receive more
        ;; buffer slots than that file pipe can accept.
        (when (< (splicer-limit s) main-size)
          (let ((shrunk (set-pipe-size (splicer-main-w s) (splicer-limit s)
                                       :fallback (splicer-limit s))))
            (setf (splicer-limit s) (min (splicer-limit s) shrunk))))
        t)
    (error () nil)))

(defun lease-workers (s)
  "Lease pool workers for the live file outputs of splicer S, once."
  ;; The lease and its worker counts are untyped.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((job (splicer-job s))
         (nfiles (job-nfiles job))
         (active (loop for i from 1 to nfiles
                       count (output-live-p job i))))
    (when (and (null (splicer-lease s)) (> active 0))
      (setf (splicer-lease s) (conslib.pool:checkout-workers
                               active :buffer-size +buffer-size+
                                      :pad-before 0 :pad-after 0)
            (splicer-assigned s) (make-array (1+ nfiles) :initial-element nil)
            (splicer-results s) (make-array (1+ nfiles) :initial-element nil))
      (loop with cap = (conslib.pool:lease-worker-count (splicer-lease s))
            with wi = 0
            for i from 1 to nfiles
            while (< wi cap)
            when (output-live-p job i)
              do (setf (svref (splicer-assigned s) i) wi)
                 (incf wi)))))

(defun tee-pipe (from to n)
  "tee(2) up to N bytes from pipe FROM into pipe TO, retrying on EINTR."
  ;; The result of the syscall is a signed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for m = (%tee from to n 0)
        unless (and (< m 0) (= (errno) sb-posix:eintr))
          return m))

(defun copy-to-file-pipes (s n)
  "Duplicate the N bytes of the main pipe into every live file's pipe."
  ;; Byte counts are signed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with job = (splicer-job s)
        for i from 1 to (job-nfiles job)
        when (output-live-p job i)
          do (let ((m (tee-pipe (splicer-main-r s) (output-pipe-w job i) n)))
               (unless (= m n)
                 (fail-output job i (if (< m 0) (errno) sb-posix:eio))))))

(defun dispatch-drain (s i n wi)
  "Have worker WI move N bytes to file output I of splicer S."
  ;; The closure carries boxed counts and descriptors.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((job (splicer-job s))
        (results (splicer-results s))
        (rd (output-pipe-r (splicer-job s) i)))
    (setf (svref results i) nil)
    (conslib.pool:dispatch-worker
     (splicer-lease s) wi
     (lambda (buf-sap)
       (setf (svref results i)
             (handler-case (drain-to-output job i rd n buf-sap)
               (error () sb-posix:eio)))))))

(defun dispatch-drains (s n)
  "Start the pooled drains of an N byte round."
  (loop with job = (splicer-job s)
        for i from 1 to (job-nfiles job)
        for wi = (assigned-worker s i)
        when (and wi (output-live-p job i))
          do (setf (splicer-in-flight s) t)
             (dispatch-drain s i n wi)))

(defun drain-standard-output (s n)
  "Consume the N bytes of the main pipe into standard output."
  ;; Byte counts and descriptors are passed boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((job (splicer-job s))
        (rd (splicer-main-r s)))
    (if (output-live-p job 0)
        (multiple-value-bind (e left)
            (drain-to-output job 0 rd n nil)
          (when e
            (fail-output job 0 e)
            (discard-from-pipe job rd left)))
        (discard-from-pipe job rd n))))

(defun finish-drains (s n)
  "Wait for the pooled drains and do the unassigned ones here."
  ;; Byte counts and descriptors are passed boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (splicer-lease s) (splicer-in-flight s))
    (conslib.pool:wait-lease (splicer-lease s))
    (setf (splicer-in-flight s) nil))
  (loop with job = (splicer-job s)
        for i from 1 to (job-nfiles job)
        when (output-live-p job i)
          do (let ((e (if (assigned-worker s i)
                          (svref (splicer-results s) i)
                          (drain-to-output job i (output-pipe-r job i) n
                                           nil))))
               (when e (fail-output job i e)))))

(defun splice-rounds (s threads)
  "Copy standard input round by round through the pipes of splicer S.
   THREADS and the return values are as for COPY-SPLICE."
  ;; Byte counts are signed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with job = (splicer-job s)
        with rounds of-type fixnum = 0
        while (> (job-live job) 0)
        do (unless (poll-first-output job)
             (let ((n (%splice 0 (null-sap) (splicer-main-w s) (null-sap)
                               (splicer-limit s) 0)))
               (cond ((> n 0)
                      (incf rounds)
                      (when (and threads (>= rounds +threads-after-rounds+))
                        (lease-workers s))
                      (copy-to-file-pipes s n)
                      (dispatch-drains s n)
                      (drain-standard-output s n)
                      (finish-drains s n))
                     ((= n 0) (return nil))
                     ((= (errno) sb-posix:eintr))
                     ;; EINVAL before anything moved: splice will not do it.
                     ((and (zerop rounds) (= (errno) sb-posix:einval))
                      (return :unsupported))
                     (t (return (values :read-error (errno)))))))))

(defun close-splicer (s)
  "Release the workers and descriptors held by splicer S."
  (when (and (splicer-lease s) (splicer-in-flight s))
    (ignore-errors (conslib.pool:wait-lease (splicer-lease s)))
    (setf (splicer-in-flight s) nil))
  (when (splicer-lease s)
    (conslib.pool:release-workers (splicer-lease s)))
  (dolist (fd (splicer-created s))
    (ignore-errors (sb-posix:close fd)))
  (let ((devnull (job-devnull (splicer-job s))))
    (when (>= devnull 0)
      (setf (job-devnull (splicer-job s)) -1)
      (ignore-errors (sb-posix:close devnull)))))

(defun %splice-straight (job)
  "With no files to write, splice standard input straight into standard output,
which works when either is a pipe.  Returns true at the end of input.  NIL
means that the general copy should go on from here, and it also reports what
failed."
  (declare (type job job))
  ;; Byte counts are signed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop while (> (job-live job) 0)
        do (unless (poll-first-output job)
             (let ((n (%splice 0 (null-sap) 1 (null-sap) +pipe-size+ 0)))
               (cond ((> n 0))
                     ((= n 0) (return t))
                     ;; A splice that fails has moved nothing.
                     ((/= (errno) sb-posix:eintr) (return nil)))))))

(defun copy-splice (job &key (threads t))
  "Returns NIL at end of input, :UNSUPPORTED if splice cannot be used
   (before anything was consumed), or (VALUES :READ-ERROR ERRNO).
   With THREADS, file drains move to pooled worker threads once the stream
   is long."
  ;; The keyword argument is passed boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Into a pipe, the large pipe of the general copy does better.
  (if (and (zerop (job-nfiles job))
           (not (isapipe 1))
           (%splice-straight job))
      nil
      (let ((s (make-splicer job)))
        (unwind-protect
             (if (open-splice-pipes s)
                 (splice-rounds s threads)
                 :unsupported)
          (close-splicer s)))))

;;; copy.cl ends here
