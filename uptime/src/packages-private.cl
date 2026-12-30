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

(defpackage #:uptime.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:strerror
   #:*program-name*
   #:+unix-to-universal+
   #:format-local-time
   #:%getloadavg)
  (:import-from #:conslib.utmp
   #:utmp-entry
   #:utmp-entry-ut-type
   #:utmp-entry-ut-tv-sec
   #:+boot-time+
   #:+user-process+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:user-process-p)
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
   #:print-uptime
   #:uptime-driver))

;;; The package UPTIME.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:uptime.driver
  (:use #:cl #:uptime.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:parse-standard-args
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:conslib.utmp
   #:run-with-utmp-operand))

;;; packages-private.cl ends here
