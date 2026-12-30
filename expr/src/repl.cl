;;; repl.cl -- expr as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:expr.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun expr:expr (&rest tokens)
  "Evaluate an expression given as TOKENS (atoms are coerced to strings; a
single list argument is also accepted). Returns an integer or string."
  (let* ((conslib.common:*program-name* "expr")
         (expr.api:*exit-on-error* nil)
         (strs (mapcar #'princ-to-string (conslib.lisp:operands tokens)))
         (val (expr.api:evaluate-expr strs)))
    (ecase (expr.api:expr-value-type val)
      (:int (expr.api:expr-value-int val))
      (:str (expr.api:expr-value-str val)))))

(defun expr:expr-string (&rest tokens)
  "Return what EXPR writes for TOKENS, as a string."
  (format nil "~a~%" (apply #'expr:expr tokens)))

;;; repl.cl ends here
