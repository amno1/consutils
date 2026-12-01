;;; packages.cl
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

(defpackage #:expr.cli
  (:nicknames #:expr)
  (:use #:cl #:expr.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:print-version-info
   #:usage-fail
   #:write-all
   #:system-octets
   #:with-help-and-version)
  (:import-from #:expr.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%setlocale
   #:*invocation-name*
   #:*program-name*
   #:+exit-failure+
   #:+exit-false+
   #:+exit-invalid+
   #:+lc-all+
   #:diag
   #:diag-errno)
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
   #:expr-config
   #:make-expr-config
   #:expr-config-action
   #:expr-config-tokens
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
