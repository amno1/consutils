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

;;; Option parsing for expr: GNU parse_long_options (--help/--version only when
;;; given as the sole argument), single `--' removal, and missing-operand check.

;;; Code:

(in-package :expr)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (expr-config (:copier nil))
  (action :eval :type (member :eval :help :version))
  (tokens nil :type list))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a EXPRESSION
  or:  ~a OPTION

      --help
         display this help and exit
      --version
         output version information and exit

Print the value of EXPRESSION to standard output.  A blank line below
separates increasing precedence groups.  EXPRESSION may be:

  ARG1 | ARG2       ARG1 if it is neither null nor 0, otherwise ARG2

  ARG1 & ARG2       ARG1 if neither argument is null or 0, otherwise 0

  ARG1 < ARG2       ARG1 is less than ARG2
  ARG1 <= ARG2      ARG1 is less than or equal to ARG2
  ARG1 = ARG2       ARG1 is equal to ARG2
  ARG1 != ARG2      ARG1 is unequal to ARG2
  ARG1 >= ARG2      ARG1 is greater than or equal to ARG2
  ARG1 > ARG2       ARG1 is greater than ARG2

  ARG1 + ARG2       arithmetic sum of ARG1 and ARG2
  ARG1 - ARG2       arithmetic difference of ARG1 and ARG2

  ARG1 * ARG2       arithmetic product of ARG1 and ARG2
  ARG1 / ARG2       arithmetic quotient of ARG1 divided by ARG2
  ARG1 % ARG2       arithmetic remainder of ARG1 divided by ARG2

  STRING : REGEXP   anchored pattern match of REGEXP in STRING

  match STRING REGEXP        same as STRING : REGEXP
  substr STRING POS LENGTH   substring of STRING, POS counted from 1
  index STRING CHARS         index in STRING where any CHARS is found, or 0
  length STRING              length of STRING
  + TOKEN                    interpret TOKEN as a string, even if it is a
                               keyword like 'match' or an operator like '/'

  ( EXPRESSION )             value of EXPRESSION

Beware that many operators need to be escaped or quoted for shells.
Comparisons are arithmetic if both ARGs are numbers, else lexicographical.
Pattern matches return the string matched between \\( and \\) or null; if
\\( and \\) are not used, they return the number of characters matched or 0.

Exit status is 0 if EXPRESSION is neither null nor 0, 1 if EXPRESSION is null
or 0, 2 if EXPRESSION is syntactically invalid, and 3 if an error occurred.
~%~?" *invocation-name* *invocation-name* *help-header* '("expr")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "expr (CL consutils) ~a~%~a
Original coreutils version written by Mike Parker, James Youngman, and
Paul Eggert.
"
          *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into an EXPR-CONFIG.

Exits 2 on missing operand."
  (declare (type list args))
  ;; GNU parse_long_options only recognizes --help / --version when argc == 2.
  (when (and args (null (rest args)))
    (let ((arg (cstr (first args))))
      (when (and (> (length arg) 2) (string= "--" arg :end2 2))
        (let* ((opt (subseq arg 2))
               (len (length opt)))
          (cond
            ((and (<= len 4) (string= opt "help" :end2 len))
             (return-from parse-cli-args (make-expr-config :action :help)))
            ((and (<= len 7) (string= opt "version" :end2 len))
             (return-from parse-cli-args
               (make-expr-config :action :version))))))))
  (when (and args (string= (cstr (first args)) "--"))
    (setf args (rest args)))
  (when (null args)
    (diag "missing operand")
    (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                               *invocation-name*))
    (sb-ext:exit :code +exit-invalid+ :abort t))
  (make-expr-config :action :eval :tokens args))

;;; cli-options.cl ends here
