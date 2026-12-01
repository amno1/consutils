;;; pwd-driver.cl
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

;;; Output layer. RUN prints the path (or an error diagnostic) and returns
;;; the exit status so library callers can inspect it without sb-ext:exit.

;;; Code:

(in-package :pwd.api)

(declaim (optimize (speed 3) (safety 1)))

(defun run
    (&key logical (stream *standard-output*) (error-stream *error-output*))
  "Print the current directory to STREAM using physical or logical mode.
   Return 0 on success, 1 on failure."
  (handler-case
      (let ((path (current-directory :logical logical)))
        (write-line path stream)
        (finish-output stream)
        0)
    (error (e)
      (format error-stream "pwd: ~a~%" e)
      (ignore-errors (finish-output error-stream))
      1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...~%" "pwd")
  (format stream "Print the full filename of the current working directory.~%~%~
                  Mandatory arguments to long options are mandatory for short ~
                  options too.~%~
                    -L, --logical     use PWD from environment, even if it ~
                  contains symlinks~%~
                    -P, --physical    resolve all symlinks~%~
                        --help        display this help and exit~%~
                        --version     output version information and exit~%~%~
                  If no option is specified, -P is assumed.~%~%~
                  NOTE: your shell may have its own version of pwd, which ~
                  usually supersedes~%~
                  the version described here.  Please refer to your shell's ~
                  documentation~%~
                  for details about the options it supports.
~%~?" *help-header* '("pwd")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "pwd (CL consutils) ~a~%~a
Original coreutils version written by Jim Meyering.
"
          *version* *copyright-header*))

;;; pwd-driver.cl ends here
