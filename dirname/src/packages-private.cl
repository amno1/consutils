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

(defpackage #:dirname.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:needs-shell-quote-p
   #:shell-quote
   #:dir-name
   #:dir-len
   #:last-component-start)
  (:export
   #:dirname
   #:dir-len
   #:last-component-start
   #:output-dirname
   #:dirname-batch
   #:shell-quote
   #:needs-shell-quote-p))

;;; The package DIRNAME.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:dirname.driver
  (:use #:cl #:dirname.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:program-usage-failure
   #:usage-failure
   #:*invocation-name*
   #:write-name-lines
   #:listing-quoting-style
   #:with-cli-args
   #:print-version-info))

;;; packages-private.cl ends here
