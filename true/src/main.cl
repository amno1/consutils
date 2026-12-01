;;; main.cl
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

;;; Entry points for the two built binaries. :TRUE builds `true` and
;;; :FALSE builds `false` — same source, different entry point, exactly
;;; like true-true.c / true-false.c supply the mode to true.c.

;;; Code:

(in-package :true)

(declaim (optimize (speed 3) (safety 1)))

(consutils.common:read-names-as-bytes)

(defun %main (mode)
  (let ((status
          (handler-case
              (run mode (rest sb-ext:*posix-argv*))
            (error (e)
              (format *error-output* "~a: ~a~%" (mode-program-name mode) e)
              (ignore-errors (finish-output *error-output*))
              1))))
    (sb-ext:exit :code status :abort t)))

(defun main-true ()
  (%main :true))

(defun main-false ()
  (%main :false))

;;; main.cl ends here
