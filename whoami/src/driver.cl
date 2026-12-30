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

;;; RUN performs operand validation, looks up the effective uid, and
;;; formats the result. Returns the exit status so library callers can
;;; inspect it without sb-ext:exit.

;;; Code:

(in-package #:whoami.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (operands &key stream (error-stream *error-output*))
  "Execute whoami. Return 0 on success, 1 on error.  The name goes to STREAM,
or without one to standard output in the bytes the system gave."
  ;; whoami accepts no operands — any at all is an error.
  (when operands
    (format error-stream "~a: extra operand ~a~%"
            *program-name* (quote-arg (first operands)))
    (try-help error-stream)
    (finish-output error-stream)
    (return-from run 1))

  (multiple-value-bind (name errno uid) (current-user-name)
    (cond
      (name
       (cond (stream
              (write-line name stream)
              (finish-output stream)
              0)
             (t (write-names (concatenate 'string (the string name)
                                          (string #\Newline))))))
      (t
       (format error-stream "~a: cannot find name for user ID ~d~@[: ~a~]~%"
               *program-name* uid
               (when (plusp (the (signed-byte 32) errno))
                 (strerror errno)))
       (finish-output error-stream)
       1))))

;;; driver.cl ends here
