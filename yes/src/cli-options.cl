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

;;; Mirrors parse_gnu_standard_options_only with scan_all = true:
;;; scan ARGV for --help / --version until the first non-option (or
;;; `--'). Unknown options (short or long) are fatal; every non-option
;;; terminates the scan and the remainder become operands.

;;; Code:

(in-package :yes)

(declaim (optimize (speed 3) (safety 1)))

(defvar *program-name* "yes"
  "Name shown in usage/error messages, set from argv[0].")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [STRING]...~%  or:  ~a OPTION~%"
          *program-name* *program-name*)
  (format stream
          "Repeatedly output a line with all specified STRING(s), or 'y'.~%~%~
                  Mandatory arguments to long options are mandatory for short ~
           options too.~%~
                  ~8@T--help     display this help and exit~%~
                  ~8@T--version  output version information and exit
~%~?" *help-header* '("yes")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "yes (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (the list after argv[0]).  Returns (VALUES OPERANDS TERMINAL),
where TERMINAL is :HELP, :VERSION or NIL."
  (parse-standard-args args))

;;; cli-options.cl ends here
