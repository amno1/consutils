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

(defpackage #:printf.cli
  (:nicknames #:printf)
  (:use #:cl #:printf.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:%setlocale
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:+lc-numeric+)
  (:import-from #:printf.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:diag)
  (:export
   #:parse-integer-argument
   #:parse-long-double
   #:long-double
   #:make-long-double
   #:long-double-kind
   #:long-double-sign
   #:long-double-mantissa
   #:long-double-exponent
   #:format-float
   #:format-integer
   #:print-formatted
   #:run
   #:main))

;;; packages.cl ends here
