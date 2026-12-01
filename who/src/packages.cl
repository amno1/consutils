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

(defpackage #:who.cli
  (:nicknames #:who)
  (:use #:cl #:who.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:usage-fail
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:with-cli-args
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:who.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:who-config-do-lookup
   #:who-config-include-exit
   #:who-config-include-heading
   #:who-config-include-idle
   #:who-config-include-mesg
   #:who-config-my-line-only
   #:who-config-need-boottime
   #:who-config-need-clockchange
   #:who-config-need-deadprocs
   #:who-config-need-initspawn
   #:who-config-need-login
   #:who-config-need-runlevel
   #:who-config-need-users
   #:who-config-short-list
   #:who-config-short-output
   #:who-config-time-format
   #:who-config-time-format-width)
  (:export
   #:utmp-entry
   #:+empty+
   #:+run-lvl+
   #:+boot-time+
   #:+new-time+
   #:+old-time+
   #:+init-process+
   #:+login-process+
   #:+user-process+
   #:+dead-process+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:idle-string
   #:time-string
   #:format-time-string
   #:extract-trimmed-name
   #:is-tty-writable-p
   #:hard-locale-time-p
   #:quote-auto
   #:needs-shell-quote-p
   #:print-line
   #:print-user
   #:print-boottime
   #:print-deadprocs
   #:print-login
   #:print-initspawn
   #:print-clockchange
   #:print-runlevel
   #:print-heading
   #:who-config
   #:scan-entries
   #:list-entries-who
   #:who
   #:parse-cli-args
   #:print-help
   #:print-version
   #:main))

;;; packages.cl ends here
