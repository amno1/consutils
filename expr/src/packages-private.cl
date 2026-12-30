;;; packages-private.cl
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

(in-package #:cl-user)

(defpackage #:expr.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:conslib.common
   #:%strcoll
   #:system-octets
   #:system-string
   #:errno
   #:cstr
   #:with-cstrings
   #:clear-errno
   #:quote-arg
   #:%free
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit)
  (:export
   #:expr-value
   #:make-int-value
   #:make-str-value
   #:expr-value-type
   #:expr-value-int
   #:expr-value-str
   #:expr-value-null-p
   #:expr-value-to-string
   #:expr-value-to-int
   #:evaluate-expr
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code

   ;; For expr.driver.
   #:+exit-failure+
   #:+exit-false+
   #:+exit-invalid+))

;;; The package EXPR.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:expr.driver
  (:use #:cl #:expr.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:*invocation-name*
   #:*program-name*
   #:*out*
   #:%setlocale
   #:+lc-all+
   #:define-main
   #:diag-errno
   #:flush-output-buffer
   #:out-byte
   #:out-octets
   #:print-version-info
   #:system-octets
   #:usage-fail
   #:with-help-and-version)
  (:import-from #:expr.api
   #:+exit-failure+
   #:+exit-false+
   #:+exit-invalid+))

;;; packages-private.cl ends here
