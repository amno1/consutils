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

;;; Option parsing for link: parse_gnu_standard_options_only (--help,
;;; --version), `--', POSIXLY_CORRECT permutation control, and 2-operand
;;; validation.

;;; Code:

(in-package #:link.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a FILE1 FILE2
  or:  ~a OPTION
Call the link function to create a link named FILE2 to an existing FILE1.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *invocation-name* *help-header* '("link")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "link" "Michael Stone" stream))

(defun parse-cli-args (args)
  "Return the two operands in ARGS, and :HELP or :VERSION if that is asked
for.  Exits 1 on error."
  (multiple-value-bind (operands terminal) (parse-standard-args args)
    (unless terminal
      (cond
        ((null operands)
         (program-usage-failure "missing operand"))
        ((null (cdr operands))
         (program-usage-failure "missing operand after ~a"
                                (quote-arg (first operands))))
        ((cddr operands)
         (program-usage-failure "extra operand ~a"
                                (quote-arg (third operands))))))
    (values operands terminal)))

;;; cli-options.cl ends here
