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

;;; RUN: the main of printf.c.  It returns the exit status.

;;; Code:

(in-package :printf.api)

(declaim (optimize (speed 3) (safety 1)))

(defun run (format-string arguments)
  "Print FORMAT-STRING with ARGUMENTS (lists of strings) like printf.
   Returns the exit status."
  (declare (type string format-string)
           (type list arguments))
  (setf *exit-status* 0
        *posixly-correct* (and (sb-ext:posix-getenv "POSIXLY_CORRECT") t)
        (fill-pointer *out*) 0)
  (let ((status
          (catch 'printf-exit
            (let ((fmt (system-octets format-string))
                  (args (map 'simple-vector #'system-octets arguments)))
              (declare (type octets fmt)
                       (type simple-vector args))
              (loop
                (let ((used (print-formatted fmt args)))
                  (declare (type fixnum used))
                  (setf args (subseq args used))
                  (unless (and (> used 0) (> (length args) 0))
                    (return))))
              (when (> (length args) 0)
                (diag "warning: ignoring excess arguments, starting with ~a"
                      (quote-arg (the octets (aref args 0)))))
              *exit-status*))))
    ;; whatever the reason for stopping, what was printed is written
    (let ((e (flush-output-buffer)))
      (cond (e (diag "write error: ~a" (strerror e)) 1)
            (t status)))))

;;; driver.cl ends here
