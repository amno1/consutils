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

(defpackage #:unlink.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:shell-quote
   #:strerror
   #:*program-name*)
  (:export
   #:unlink-file
   #:+unlink-success+
   #:+unlink-failure+
   #:unlink-driver))

;;; The package UNLINK.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:unlink.driver
  (:use #:cl #:unlink.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:program-usage-failure
   #:quote-arg
   #:parse-standard-args
   #:print-version-info
   #:with-help-and-version))

;;; packages-private.cl ends here
