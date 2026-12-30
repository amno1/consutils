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

(defpackage #:printf.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:octal-digit-char-p
   #:uppercase-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:import-from #:conslib.common
   #:out-quoted
   #:c-escape-byte
   #:strerror
   #:utf8-locale-p
   #:system-octets
   #:cached-decimal-point
   #:group-digits
   #:name-external-format
   #:out-repeat
   #:diag-errno
   #:+int-max+
   #:+long-max+
   #:+ulong-max+
   #:+exit-failure+
   #:quote-arg
   #:diag
   #:*out-stream*
   #:*out*
   #:out-byte
   #:out-octets
   #:out-string
   #:string-bytes
   #:flush-output-buffer
   #:octets)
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
   #:*out*
   #:out-byte
   #:out-octets
   #:out-string
   #:flush-output-buffer
   #:*out-stream*))

;;; The package PRINTF.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:printf.driver
  (:use #:cl #:printf.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:cstr
   #:define-main
   #:%setlocale
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:with-help-and-version
   #:+lc-all+))

;;; packages-private.cl ends here
