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

(defpackage #:uname.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:utsname-strings
   #:strerror)
  (:export
   #:system-info
   #:make-system-info
   #:system-info-sysname
   #:system-info-nodename
   #:system-info-release
   #:system-info-version
   #:system-info-machine
   #:system-info-processor
   #:system-info-hardware-platform
   #:system-info-operating-system
   #:get-system-info
   #:+all-fields+
   #:field-label
   #:uname-fields
   #:write-uname
   #:output-uname))

;;; packages-api.cl ends here
