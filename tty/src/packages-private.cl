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

(defpackage #:tty.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:%isatty)
  (:export
   #:terminalp
   #:terminal-name
   #:tty-status
   #:+exit-stdin-not-tty+
   #:+exit-usage+
   #:+exit-write-error+
   #:+exit-ttyname-failure+))

;;; The package TTY.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:tty.driver
  (:use #:cl #:tty.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:program-usage-failure
   #:*usage-exit-code*
   #:*invocation-name*
   #:quote-arg
   #:system-octets
   #:diag-errno
   #:write-all
   #:with-cli-args
   #:with-help-and-version
   #:print-version-info))

;;; packages-private.cl ends here
