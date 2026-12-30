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

(defpackage #:users.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:*program-name*
   #:quotef-arg
   #:strerror)
  (:import-from #:conslib.utmp
   #:utmp-entry
   #:+user-process+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:user-process-p
   #:extract-trimmed-name)
  (:export
   #:utmp-entry
   #:+user-process+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:extract-trimmed-name
   #:collect-user-names
   #:list-entries-users
   #:users-driver))

;;; The package USERS.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:users.driver
  (:use #:cl #:users.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:parse-standard-args
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:conslib.utmp
   #:run-with-utmp-operand))

;;; packages-private.cl ends here
