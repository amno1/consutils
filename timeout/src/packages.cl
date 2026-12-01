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

(defpackage #:timeout.cli
  (:nicknames #:timeout)
  (:use #:cl #:timeout.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:*usage-exit-code*
   #:usage-failure
   #:system-octets
   #:write-all
   #:with-cli-args
   #:quote-arg
   #:print-version-info
   #:try-help-and-exit)
  (:import-from #:timeout.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%setlocale
   #:+lc-all+
   #:*program-name*
   #:diag
   #:diag-errno
   #:write-string-fd)
  (:export
   #:+exit-timedout+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:parse-duration
   #:operand-to-sig
   #:sig-to-str
   #:run-timeout
   #:timeout-config
   #:make-timeout-config
   #:timeout-config-action
   #:timeout-config-foreground-p
   #:timeout-config-kill-after
   #:timeout-config-preserve-status-p
   #:timeout-config-term-signal
   #:timeout-config-verbose-p
   #:timeout-config-duration
   #:timeout-config-command
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
