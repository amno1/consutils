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

(defpackage #:whoami.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:errno
   #:%geteuid
   #:clear-errno)
  (:export
   #:current-user-name
   #:effective-uid
   #:user-name-by-uid))

;;; The package WHOAMI.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:whoami.driver
  (:use #:cl #:whoami.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:*program-name*
   #:strerror
   #:write-names
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:parse-standard-args
   #:print-version-info
   #:write-try-help
   #:with-help-and-version))

;;; packages-private.cl ends here
