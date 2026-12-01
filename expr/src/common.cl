;;; common.cl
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

;;; Exit statuses, multibyte and regular expression bindings of expr.

;;; Code:

(in-package :expr.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-false+ 1)
(defconstant +exit-invalid+ 2)
(defconstant +exit-failure+ 3)

(defconstant +re-pattern-buffer-size+ 64)
(defconstant +re-registers-size+ 24)
;; RE_SYNTAX_POSIX_BASIC & ~RE_CONTEXT_INVALID_DUP & ~RE_NO_EMPTY_RANGES
(defconstant +expr-re-syntax+ #x2c6)

(defvar *invocation-name* "expr"
  "argv[0] as typed, which Try --help diagnostics and Usage use.")

(declaim (inline %mb-cur-max))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("__ctype_get_mb_cur_max" %mb-cur-max)
      sb-alien:unsigned-long))

(declaim (inline %mbrtowc))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("mbrtowc" %mbrtowc) sb-alien:unsigned-long
    (pwc sb-sys:system-area-pointer)
    (s sb-sys:system-area-pointer)
    (n sb-alien:unsigned-long)
    (ps sb-sys:system-area-pointer)))

(sb-alien:define-alien-variable ("re_syntax_options" %re-syntax-options)
    sb-alien:unsigned-long)

(declaim (inline %re-compile-pattern))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("re_compile_pattern" %re-compile-pattern)
      (sb-alien:c-string :external-format :latin-1)
    (pattern sb-sys:system-area-pointer)
    (length sb-alien:unsigned-long)
    (buffer sb-sys:system-area-pointer)))

(declaim (inline %re-match))
(sb-alien:define-alien-routine ("re_match" %re-match) sb-alien:int
  (buffer sb-sys:system-area-pointer)
  (string sb-sys:system-area-pointer)
  (length sb-alien:int)
  (start sb-alien:int)
  (regs sb-sys:system-area-pointer))

(declaim (inline %regfree))
(sb-alien:define-alien-routine ("regfree" %regfree) sb-alien:void
  (buffer sb-sys:system-area-pointer))

(defmacro with-c-bytes ((sap-var len-var string) &body body)
  "Pin a NUL-terminated copy of the bytes of STRING and bind SAP-VAR to it and
LEN-VAR to their count."
  (let ((vec (gensym "VEC"))
        (octets (gensym "OCTETS"))
        (n (gensym "LEN")))
    `(let* ((,octets (system-octets ,string))
            (,n (length ,octets))
            (,vec (make-array (1+ ,n) :element-type '(unsigned-byte 8)
                                      :initial-element 0)))
       (replace ,vec ,octets)
       (sb-sys:with-pinned-objects (,vec)
         (let ((,sap-var (sb-sys:vector-sap ,vec))
               (,len-var ,n))
           ,@body)))))

(defun expr-die (code control &rest args)
  "Emit a diagnostic and exit immediately with CODE (or signal EXIT-ERROR)."
  (apply #'diag control args)
  (maybe-exit code))

;;; common.cl ends here
