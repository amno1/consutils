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

(defpackage #:date.cli
  (:nicknames #:date)
  (:use #:cl #:date.api)
  (:import-from #:consutils.common
   #:fd-mode
   #:mode-type-p
   #:+s-ifdir+
   #:program-usage-failure
   #:*invocation-name*
   #:maybe-exit
   #:out-octets
   #:out-byte
   #:flush-output-buffer
   #:argmatch-message
   #:*help-header*
   #:define-main
   #:usage-failure
   #:with-cli-args
   #:system-octets
   #:name-external-format
   #:quote-arg
   #:print-version-info
   #:argmatch)
  (:import-from #:date.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%setlocale
   #:+lc-all+
   #:with-tz
   #:diag
   #:diag-errno
   #:quotef-arg)
  (:export
   #:current-time
   #:time-resolution
   #:set-system-time
   #:file-mtime
   #:adjust-resolution
   #:format-date
   #:parse-posix-time
   #:parse-datetime
   #:date-config
   #:make-date-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
