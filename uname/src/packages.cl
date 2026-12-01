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

(defpackage #:uname.cli
  (:nicknames #:uname)
  (:use #:cl #:uname.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:program-basename
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:with-cli-args
   #:parse-standard-args
   #:print-version-info)
  (:import-from #:uname.api
   #:cstr
   #:cstring
   #:with-cstrings)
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
   #:uname-fields
   #:write-uname
   #:output-uname
   #:uname-config
   #:make-uname-config
   #:uname-config-action
   #:uname-config-mode
   #:uname-config-fields
   #:uname-config-all-p
   #:uname-config-labeled
   #:parse-cli-args
   #:print-help
   #:print-version
   #:main))

;;; packages.cl ends here
