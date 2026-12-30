;;; driver.cl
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

;;; Opens the outputs, picks the copy loop, closes everything.  RUN does
;;; not exit the process; it returns the status.

;;; Code:

(in-package #:tee.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun make-output-job (files policy &key append)
  "A job copying to standard output and FILES under the error POLICY.
When APPEND is true, file outputs start in :RW drain mode because splice(2)
rejects O_APPEND file descriptors."
  (declare (type list files))
  (let ((nfiles (length files)))
    (flet ((per-output (initial)
             (make-array (1+ nfiles) :initial-element initial)))
      (let ((modes (per-output (if append :rw :splice))))
        (when append
          (setf (svref modes 0) :splice))
        (make-job :names (coerce (cons "standard output" files) 'simple-vector)
                  :fds (per-output -1)
                  :pollable (per-output nil)
                  :drain-modes modes
                  :pipes (per-output nil)
                  :nfiles nfiles
                  :policy policy
                  :pipe-check (and (member policy '(:warn-nopipe :exit-nopipe))
                                   (iopoll-input-ok 0)))))))

(defun add-output (job i fd)
  "Make FD output I of JOB."
  (setf (svref (job-fds job) i) fd
        (svref (job-pollable job) i) (and (job-pipe-check job) (isapipe fd))))

(defun open-output (job i name flags)
  "Open the file NAME with FLAGS as output I of JOB."
  (handler-case
      (progn
        (add-output job i (sb-posix:open name flags #o666))
        (incf (job-live job)))
    (sb-posix:syscall-error (e)
      (diag "~a: ~a" (quote-name name) (strerror (sb-posix:syscall-errno e)))
      (setf (job-ok job) nil)
      (when (member (job-policy job) '(:exit :exit-nopipe))
        (throw 'tee-exit 1)))))

(defun open-outputs (job files append)
  "Set up standard output and FILES, appending to them if APPEND."
  (add-output job 0 1)
  (setf (job-live job) 1)
  (loop with flags = (logior sb-posix:o-wronly sb-posix:o-creat
                             (if append sb-posix:o-append sb-posix:o-trunc))
        for name in files
        for i of-type fixnum from 1
        do (open-output job i name flags)))

(defun splice-outputs (job method)
  "Copy by splicing, falling back to read and write unless METHOD is
   :SPLICE.  Returns the values of the copy loop."
  (multiple-value-bind (state err)
      (copy-splice job :threads (not (sb-ext:posix-getenv "TEE_NO_THREADS")))
    (case state
      ((nil) nil)
      (:unsupported
       (when (eq method :splice)
         (diag "splice is not available here")
         (throw 'tee-exit 1))
       (copy-read-write job))
      (t (values state err)))))

(defun copy-outputs (job method)
  "Copy standard input to the outputs of JOB using METHOD."
  (multiple-value-bind (kind errno)
      (if (eq method :read-write)
          (copy-read-write job)
          (splice-outputs job method))
    (when kind
      (diag "read error: ~a" (strerror errno))
      (setf (job-ok job) nil))))

(defun close-output (job i)
  "Close file output I of JOB if it is still open."
  (let ((fd (svref (job-fds job) i)))
    (when (>= (the fixnum fd) 0)
      (setf (svref (job-fds job) i) -1)
      (handler-case (sb-posix:close fd)
        (sb-posix:syscall-error (e)
          (diag "~a: ~a" (quote-name (svref (job-names job) i))
                (strerror (sb-posix:syscall-errno e)))
          (setf (job-ok job) nil))))))

(defun close-standard-input ()
  "Close standard input, exiting with status 1 if that fails."
  (handler-case (sb-posix:close 0)
    (sb-posix:syscall-error (e)
      (diag "standard input: ~a" (strerror (sb-posix:syscall-errno e)))
      (throw 'tee-exit 1))))

(defun %abandon (job)
  "Release what JOB still holds, without printing anything.  An output may
still be open if we exited part way through."
  ;; The descriptors are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for i from 1 to (job-nfiles job)
        for fd = (svref (job-fds job) i)
        when (>= (the fixnum fd) 0)
          do (setf (svref (job-fds job) i) -1)
             (ignore-errors (sb-posix:close fd)))
  (unless (zerop (sb-sys:sap-int (job-buffer job)))
    (%free (job-buffer job))))

(defun run (config &key close-stdin)
  "Copy standard input to standard output and the files of CONFIG.  Returns
the exit status.  CLOSE-STDIN closes standard input afterwards, as the program
does."
  ;; The job buffer is a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (catch 'tee-exit
    (let* ((files (tee-config-files config))
           (job (make-output-job files (tee-config-output-error config)
                                 :append (tee-config-append config))))
      (unwind-protect
           (progn
             (open-outputs job files (tee-config-append config))
             (copy-outputs job (tee-config-method config))
             ;; Close the files, but not standard output.
             (loop for i from 1 to (job-nfiles job)
                   do (close-output job i))
             (when close-stdin
               (close-standard-input))
             (if (job-ok job) 0 1))
        (%abandon job)))))

;;; driver.cl ends here
