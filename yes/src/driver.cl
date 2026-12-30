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

;;; The write loop. RUN does not exit the process; it returns the exit
;;; status so library callers can inspect it.

;;; Code:

(in-package #:yes.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %stdout-stream ()
  "Return an unbuffered character stream wrapping fd 1, so each
   write-string translates to one write(2) with the full buffer
   (matching the C program's `full_write(STDOUT_FILENO, buf, bufused)`).
   Falls back to *standard-output* if SBCL cannot wrap fd 1 directly."
  (handler-case
      (sb-sys:make-fd-stream 1
                             :output t
                             :element-type :default
                             :buffering :none
                             :auto-close nil
                             :name "yes-stdout")
    (error () *standard-output*)))

(defun run (operands &key max-iterations stream (error-stream *error-output*))
  "Execute the yes loop.
   OPERANDS — list of strings (or NIL for the default \"y\").
   MAX-ITERATIONS — NIL = loop forever (CLI behaviour); a positive integer
                    limits iterations (useful for testing).
   STREAM — output stream; when NIL and MAX-ITERATIONS is NIL the loop
            runs on file descriptor 1 (splice, vmsplice, write: see
            fastio.cl); otherwise on an unbuffered stream.
   ERROR-STREAM — where diagnostics go.
   Returns the exit status: 0 on a max-iterations exit, 130 for Ctrl+C,
   1 for a write error."
  (let ((pattern (build-yes-pattern (or operands (list "y")))))
    (if (and (null stream) (null max-iterations))
        (handler-case
            (let ((errno (write-forever
                          (system-octets pattern))))
              (format error-stream "~a: standard output: ~a~%" *program-name*
                      (strerror errno))
              (ignore-errors (finish-output error-stream))
              1)
          (sb-sys:interactive-interrupt ()
            (ignore-errors (finish-output error-stream))
            130))
        (run-on-stream pattern max-iterations stream error-stream))))

(defun run-on-stream (pattern max-iterations stream error-stream)
  (declare (type string pattern)
           (type (or null fixnum) max-iterations))
  (handler-case
      (let* ((out (or stream (%stdout-stream)))
             (buffer (build-filled-buffer pattern))
             (line-len (length pattern)))
        (declare (type simple-string buffer)
                 (type fixnum line-len))
        (cond ((or (zerop line-len)
                   (and max-iterations (<= max-iterations 0)))
               0)
              (max-iterations
               (let ((per-write (floor (length buffer) line-len)))
                 (declare (type fixnum per-write))
                 (multiple-value-bind (writes rest)
                     (floor max-iterations per-write)
                   (dotimes (i writes)
                     (write-string buffer out))
                   (when (plusp rest)
                     (write-string buffer out :end (* rest line-len)))
                   (finish-output out)
                   0)))
              (t
               (loop (write-string buffer out)))))
    (sb-sys:interactive-interrupt ()
      (ignore-errors (finish-output error-stream))
      130)
    (error (e)
      (format error-stream "~a: standard output: ~a~%" *program-name* e)
      (ignore-errors (finish-output error-stream))
      1)))

;;; driver.cl ends here
