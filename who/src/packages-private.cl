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

(defpackage #:who.api
  (:use #:cl)
  (:import-from #:character-classes
   #:printing-char-p)
  (:import-from #:conslib.common
   #:cstr
   #:with-cstrings
   #:+unix-to-universal+
   #:%ttyname
   #:hard-locale-time-p
   #:format-local-time)
  (:import-from #:conslib.utmp
   #:utmp-entry
   #:utmp-entry-ut-type
   #:utmp-entry-ut-pid
   #:utmp-entry-ut-line
   #:utmp-entry-ut-id
   #:utmp-entry-ut-user
   #:utmp-entry-ut-host
   #:utmp-entry-ut-term
   #:utmp-entry-ut-exit
   #:utmp-entry-ut-tv-sec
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
   #:utmp-line-status
   #:split-host
   #:user-process-p
   #:extract-trimmed-name)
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
   #:make-who-config
   #:apply-who-option
   #:finish-who-config

   ;; For who.driver.
   #:who-config-my-line-only))

;;; The package WHO.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:who.driver
  (:use #:cl #:who.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:with-cli-args
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:who.api
   #:who-config-my-line-only))

;;; packages-private.cl ends here
