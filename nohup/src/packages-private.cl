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

(defpackage #:nohup.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:cstring
   #:errno
   #:with-cstrings
   #:clear-errno
   #:%isatty
   #:%open
   #:%dup2
   #:%close
   #:%signal
   #:%getenv
   #:quoteaf-arg
   #:diag
   #:diag-errno
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:spawn-process
   #:wait-process
   #:+spawn-ignore-sighup+
   #:+spawn-reset-signals+
   #:+spawn-open-devnull+
   #:+spawn-open-nohup+
   #:+spawn-nohup-dup-stdout+
   #:+spawn-nohup-dup-stderr+)
  (:export
   #:fd-reopen
   #:open-nohup-out
   #:exec-command
   #:spawn-nohup

   ;; For nohup.driver.
   #:+f-dupfd-cloexec+))

;;; The package NOHUP.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:nohup.driver
  (:use #:cl #:nohup.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:quoteaf-arg
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:*usage-exit-code*
   #:with-help-and-version
   #:%setlocale
   #:+lc-all+
   #:%getenv
   #:%isatty
   #:%dup2
   #:%close
   #:clear-errno
   #:errno
   #:diag
   #:diag-errno
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+)
  (:import-from #:nohup.api
   #:+f-dupfd-cloexec+))

;;; packages-private.cl ends here
