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

(defpackage #:runcon.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:sap-byte-string
   #:clear-errno
   #:quote-arg
   #:quoteaf-arg
   #:with-c-argv
   #:%dlopen
   #:%dlsym
   #:%execvp
   #:*program-name*
   #:string-bytes
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+)
  (:export
   #:selinux-enabled-p
   #:get-current-context
   #:exec-command
   #:apply-selinux-context
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here
