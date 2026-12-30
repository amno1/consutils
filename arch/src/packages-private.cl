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

(defpackage #:arch.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:quote-arg
   #:utsname-strings
   #:*program-name*
   #:diag)
  (:export
   #:machine-architecture

   ;; For arch.driver.
   #:cstr
   #:cstring
   #:with-cstrings
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:strerror))

;;; The package ARCH.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:arch.driver
  (:use #:cl #:arch.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:usage-fail
   #:with-cli-args
   #:write-all
   #:quote-arg
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:arch.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:strerror))

;;; packages-private.cl ends here
