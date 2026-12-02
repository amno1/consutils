;;; packages-api.cl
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
   #:ascii-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:octal-digit-char-p
   #:uppercase-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:import-from #:consutils.common
   #:out-quoted
   #:c-escape-byte
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:utf8-locale-p
   #:system-octets
   #:cached-decimal-point
   #:group-digits
   #:%setlocale
   #:name-external-format
   #:out-repeat
   #:diag-errno
   #:+int-max+
   #:+long-max+
   #:+ulong-max+
   #:quote-arg
   #:*program-name*
   #:diag
   #:*out-stream*
   #:*out*
   #:out-byte
   #:out-octets
   #:out-string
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

;;; packages-api.cl ends here
