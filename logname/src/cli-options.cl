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

;;; parse_gnu_standard_options_only: --help and --version (abbreviations
;;; allowed), nothing else.  Any other option is a usage error, and so is
;;; any operand.  Usage errors exit with status 1, as logname.c does.

;;; Code:

(in-package :logname)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]
Print the user's login name.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("logname")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "logname" "David MacKenzie" stream))

(defun parse-cli-args (args)
  "Return :HELP or :VERSION if ARGS ask for it, else NIL.  Exits with status 1
on any other option or an operand."
  (multiple-value-bind (operands terminal) (parse-standard-args args)
    (unless terminal
      (when operands
        (program-usage-failure "extra operand ~a"
                               (quote-arg (first operands)))))
    terminal))

;;; cli-options.cl ends here
