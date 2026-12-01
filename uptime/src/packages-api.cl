;;; packages-api.cl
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
  (:import-from #:consutils.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:needs-shell-quote-p
   #:quote-auto
   #:strerror
   #:*program-name*
   #:+unix-to-universal+
   #:format-local-time
   #:%getloadavg)
  (:import-from #:consutils.utmp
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
   #:quote-auto
   #:needs-shell-quote-p
   #:print-uptime
   #:uptime-driver))

;;; packages-api.cl ends here
