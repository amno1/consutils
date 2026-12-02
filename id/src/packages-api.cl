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

(defpackage #:id.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:consutils.common
   #:group-name
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:quote-arg
   #:*program-name*
   #:diag
   #:diag-errno
   #:lookup-pwuid
   #:lookup-pwnam
   #:lookup-grgid
   #:user-groups
   #:process-groups
   #:*out-stream*
   #:*out*
   #:out-byte
   #:out
   #:flush-output-buffer)
  (:export
   #:user-name
   #:group-name
   #:lookup-user-spec
   #:process-groups
   #:user-groups
   #:out
   #:out-byte
   #:flush-output-buffer
   #:*out-stream*))

;;; packages-api.cl ends here
