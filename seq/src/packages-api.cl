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

(defpackage #:seq.api
  (:use #:cl)
  (:import-from #:character-classes
   #:ascii-char-p
   #:decimal-digit-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:import-from #:consutils.common
   #:integer-octets
   #:*out*
   #:out-byte
   #:out-octets
   #:out-repeat
   #:flush-output-buffer
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:quote-arg
   #:%setlocale
   #:*out-stream*
   #:write-all
   #:*program-name*
   #:string-bytes
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:decimal-point
   #:to-octets
   #:octets
   #:+int-max+
   #:+long-max+
   #:+lc-all+
   #:+exit-failure+)
  (:export
   #:seq-operand
   #:make-seq-operand
   #:seq-operand-value
   #:seq-operand-minus-zero-p
   #:seq-operand-width
   #:seq-operand-precision
   #:scan-arg
   #:validate-format
   #:seq-fast
   #:print-numbers
   #:+seq-fast-step-limit+
   #:all-digits-p
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here
