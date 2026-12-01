;;; cli-options.cl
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

;;; Mirrors parse_gnu_standard_options_only with scan_all=true: --help /
;;; --version are scanned until the first non-option; unknown options are
;;; fatal; the first non-option terminates scanning and everything from
;;; there on is an operand (which whoami will reject).

;;; Code:

(in-package :whoami)

(declaim (optimize (speed 3) (safety 1)))

(defvar *program-name* "whoami"
  "Name shown in usage/error messages, set from argv[0].")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...
Print the user name associated with the current effective user ID.
Same as id -un.

Mandatory arguments to long options are mandatory for short options too.
        --help     display this help and exit
        --version  output version information and exit
~%~?" *program-name* *help-header* '("whoami")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "whoami (CL consutils) ~a~%~a
Original coreutils version written by Richard Mlynarik.
" *version* *copyright-header*))

(defun try-help (&optional (stream *error-output*))
  (format stream "Try '~a --help' for more information.~%" *program-name*))

(defun parse-cli-args (args)
  "Parse ARGS (the list after argv[0]).  Returns (VALUES OPERANDS TERMINAL),
where TERMINAL is :HELP, :VERSION or NIL."
  (parse-standard-args args))

;;; cli-options.cl ends here
