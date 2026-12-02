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

(defpackage #:expr.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:consutils.common
   #:%strcoll
   #:system-octets
   #:system-string
   #:byte-string
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:clear-errno
   #:quote-arg
   #:%setlocale
   #:%free
   #:%write
   #:write-all
   #:*program-name*
   #:string-bytes
   #:write-string-fd
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:+lc-all+)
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
   #:exit-error-code))

;;; packages-api.cl ends here
