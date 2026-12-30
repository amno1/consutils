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

(defpackage #:id.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:whitespace-char-p)
  (:import-from #:conslib.common
   #:group-name
   #:errno
   #:with-cstrings
   #:lookup-pwuid
   #:lookup-pwnam
   #:user-entry-name
   #:user-entry-uid
   #:user-entry-gid
   #:user-groups
   #:process-groups
   #:*out-stream*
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

;;; The package ID.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:id.driver
  (:use #:cl #:id.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:*invocation-name*
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:diag
   #:diag-errno
   #:errno
   #:clear-errno
   #:sap-byte-string
   #:integer-octets
   #:out-name
   #:out-octets
   #:lookup-pwuid
   #:user-entry-gid
   #:*out*
   #:print-version-info)
  (:import-from #:conslib.selinux
   #:selinux-enabled-p
   #:selinux-function
   #:free-context))

;;; packages-private.cl ends here
