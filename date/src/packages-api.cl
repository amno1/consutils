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

(defpackage #:date.api
  (:use #:cl)
  (:import-from #:character-classes
   #:alphabetic-char-p
   #:decimal-digit-char-p)
  (:import-from #:consutils.common
   #:+sizeof-timespec+
   #:+clock-realtime+
   #:%clock-gettime
   #:%clock-getres
   #:%clock-settime
   #:%gmtime-r
   #:%mktime
   #:%timegm
   #:%nl-langinfo
   #:with-file-status
   #:st-mtime-sec
   #:st-mtime-nsec
   #:write-time-format
   #:+sizeof-stat+
   #:+sizeof-tm+
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:quote-arg
   #:%stat
   #:%tzset
   #:%localtime-r
   #:%strftime
   #:system-string
   #:%setlocale
   #:*program-name*
   #:diag
   #:diag-errno
   #:+lc-time+
   #:+lc-all+
   #:quotef-arg)
  (:export
   #:*rfc-email-format*
   #:*rfc-3339-specs*
   #:*iso-specs*
   #:current-time
   #:time-resolution
   #:set-system-time
   #:file-mtime
   #:adjust-resolution
   #:format-date
   #:parse-posix-time
   #:parse-datetime
   #:default-date-format))

;;; packages-api.cl ends here
