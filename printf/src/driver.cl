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

(defun %print-all (fmt args)
  "Print FMT as often as it takes ARGS; return the exit status."
  (declare (type octets fmt)
           (type simple-vector args))
  ;; The positions are sums of fixnums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((start 0))
    (declare (type fixnum start))
    (loop
      (let ((used (print-formatted fmt args start)))
        (incf start used)
        (unless (and (> used 0) (< start (length args)))
          (return))))
    (when (< start (length args))
      (report "warning: ignoring excess arguments, starting with ~a"
            (quote-arg (the octets (aref args start)))))
    *exit-status*))

(defun run (format-string arguments)
  "Print FORMAT-STRING with ARGUMENTS (lists of strings) like printf.
Returns the exit status."
  (declare (type string format-string)
           (type list arguments))
  (setf (fill-pointer *out*) 0)
  (let* ((*exit-status* 0)
         (*posixly-correct* (and (sb-ext:posix-getenv "POSIXLY_CORRECT") t))
         (*point* (list nil))
         (*write-failed* nil)
         (status (catch 'printf-exit
                   (%print-all (system-octets format-string)
                               (map 'simple-vector #'system-octets
                                    arguments)))))
    ;; whatever the reason for stopping, what was printed is written
    (let ((failed (or (flush-output-buffer) *write-failed*)))
      (cond (failed
             (diag-errno (and (not (eq failed t)) failed) "write error")
             1)
            (t status)))))

;;; driver.cl ends here
