;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Command-line option parsing and help/version text for unlink.

;;; Code:

(in-package :unlink)

(declaim (optimize (speed 3) (safety 1)))

;;; Help / version

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a FILE
  or:  ~:*~a OPTION
Call the unlink function to remove the specified FILE.

      --help     display this help and exit
      --version  output version information and exit
~%~?" *invocation-name* *help-header* '("unlink")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "unlink (CL consutils) ~a~%~a
Original coreutils version written by Michael Stone.
" *version* *copyright-header*))

;;; Option parser

(defun parse-cli-args (argv)
  "Parse command-line arguments ARGV (excluding argv[0]).  Returns (VALUES FILE
TERMINAL), where TERMINAL is :HELP, :VERSION or NIL.  Exits on error."
  (multiple-value-bind (operands terminal) (parse-standard-args argv)
    (cond
      (terminal (values nil terminal))
      ((null operands) (program-usage-failure "missing operand"))
      ((rest operands)
       (program-usage-failure "extra operand ~a"
                              (quote-arg (second operands))))
      (t (values (first operands) nil)))))

;;; cli-options.cl ends here
