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

(defpackage #:runcon.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:errno
   #:sap-byte-string
   #:clear-errno
   #:quote-arg
   #:quoteaf-arg
   #:*program-name*
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:spawn-process
   #:+spawn-reset-signals+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:exec-command)
  (:import-from #:conslib.selinux
   #:+enotsup+
   #:selinux-function
   #:selinux-enabled-p
   #:free-context
   #:file-context)
  (:import-from #:conslib.io
   #:null-sap)
  (:export
   #:selinux-enabled-p
   #:get-current-context
   #:exec-command
   #:compute-selinux-context
   #:apply-selinux-context
   #:spawn-runcon
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; The package RUNCON.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:runcon.driver
  (:use #:cl #:runcon.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:*invocation-name*
   #:maybe-exit
   #:program-usage-failure
   #:quote-arg
   #:print-version-info
   #:with-help-and-version
   #:%setlocale
   #:+lc-all+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:diag
   #:diag-errno))

;;; packages-private.cl ends here
