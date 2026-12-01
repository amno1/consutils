;;; packages.cl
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

(defpackage #:nohup.cli
  (:nicknames #:nohup)
  (:use #:cl #:nohup.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:quoteaf-arg
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:*usage-exit-code*
   #:with-help-and-version)
  (:import-from #:nohup.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%close
   #:%dup2
   #:%isatty
   #:*program-name*
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:+f-dupfd-cloexec+
   #:clear-errno
   #:diag
   #:diag-errno
   #:errno
   #:write-string-fd)
  (:export
   #:fd-reopen
   #:open-nohup-out
   #:exec-command
   #:nohup-config
   #:make-nohup-config
   #:nohup-config-action
   #:nohup-config-command
   #:nohup-config-internal-failure-code
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
