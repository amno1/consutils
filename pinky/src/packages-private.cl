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

(defpackage #:pinky.api
  (:use #:cl)
  (:import-from #:character-classes
   #:lowercase-char-p)
  (:import-from #:conslib.common
   #:cstr
   #:with-cstrings
   #:quotef-arg
   #:diag-errno
   #:lookup-pwnam
   #:user-entry-name
   #:user-entry-gecos
   #:user-entry-dir
   #:user-entry-shell
   #:hard-locale-time-p
   #:format-local-time
   #:+unix-to-universal+
   #:+exit-failure+)
  (:import-from #:conslib.utmp
   #:utmp-entry
   #:utmp-entry-ut-type
   #:utmp-entry-ut-pid
   #:utmp-entry-ut-line
   #:utmp-entry-ut-id
   #:utmp-entry-ut-user
   #:utmp-entry-ut-host
   #:utmp-entry-ut-tv-sec
   #:+utmp-file+
   #:read-utmp
   #:utmp-line-status
   #:split-host)
  (:export
   #:+utmp-file+
   #:utmp-entry
   #:utmp-entry-ut-type
   #:utmp-entry-ut-pid
   #:utmp-entry-ut-line
   #:utmp-entry-ut-id
   #:utmp-entry-ut-user
   #:utmp-entry-ut-host
   #:utmp-entry-ut-tv-sec
   #:read-utmp
   #:create-fullname
   #:idle-string
   #:time-string
   #:pinky-config
   #:make-pinky-config
   #:pinky-config-action
   #:pinky-config-short-format-p
   #:pinky-config-include-heading-p
   #:pinky-config-include-fullname-p
   #:pinky-config-include-where-p
   #:pinky-config-include-idle-p
   #:pinky-config-include-project-p
   #:pinky-config-include-plan-p
   #:pinky-config-include-home-shell-p
   #:pinky-config-do-lookup-p
   #:pinky-config-users
   #:run
   #:print-heading
   #:print-short-entry
   #:print-long-entry))

;;; The package PINKY.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:pinky.driver
  (:use #:cl #:pinky.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:program-usage-failure
   #:use-byte-output
   #:with-cli-args
   #:print-version-info
   #:with-help-and-version
   #:+exit-failure+
   #:+lc-all+
   #:%setlocale
   #:%tzset))

;;; packages-private.cl ends here
