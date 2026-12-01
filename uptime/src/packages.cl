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

(defpackage #:uptime.cli
  (:nicknames #:uptime)
  (:use #:cl #:uptime.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:*copyright-header*
   #:define-main
   #:*invocation-name*
   #:usage-fail
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:parse-standard-args)
  (:import-from #:uptime.api
   #:cstr
   #:cstring
   #:with-cstrings)
  (:export
   #:utmp-entry
   #:+user-process+
   #:+boot-time+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:get-loadavg
   #:user-process-count
   #:last-boot-time
   #:compute-uptime
   #:quote-auto
   #:needs-shell-quote-p
   #:print-uptime
   #:uptime-driver
   #:parse-cli-args
   #:print-help
   #:print-version
   #:main))

;;; packages.cl ends here
