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

(defpackage #:pathchk.api
  (:use #:cl)
  (:import-from #:character-classes
   #:word-char-p)
  (:import-from #:consutils.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:clear-errno
   #:quoteaf-arg
   #:quotef-arg
   #:with-file-status
   #:%pathconf
   #:%mbrlen
   #:system-octets
   #:system-length
   #:quote-string
   #:quote-arg
   #:*program-name*
   #:diag
   #:diag-errno
   #:+exit-failure+)
  (:export
   #:validate-file-name))

;;; packages-api.cl ends here
