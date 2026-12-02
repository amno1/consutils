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

(defpackage #:du.api
  (:use #:cl)
  (:import-from #:character-classes
   #:ascii-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:whitespace-char-p)
  (:import-from #:consutils.common
   #:out-name
   #:listing-quoting-style
   #:+at-fdcwd+
   #:+at-symlink-nofollow+
   #:+sizeof-stat+
   #:%openat
   #:%fstatat
   #:%fdopendir
   #:%readdir
   #:%closedir
   #:%close
   #:string-bytes
   #:system-string
   #:name-external-format
   #:default-quoting-style
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:utf8-locale-p
   #:byte-string
   #:*quoting-styles*
   #:match-quoting-style
   #:quote-string
   #:quote-arg
   #:quoteaf-arg
   #:quotef-arg
   #:%stat
   #:%lstat
   #:%isatty
   #:%tzset
   #:%localtime-r
   #:%fnmatch
   #:%read
   #:%setlocale
   #:*program-name*
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:argmatch
   #:u64
   #:s64
   #:+lc-all+
   #:+sizeof-tm+
   #:write-time-format
   #:with-file-status
   #:clear-errno
   #:st-mode
   #:+s-ifmt+
   #:+s-iflnk+
   #:parse-mount-line
   #:*out*
   #:out-byte
   #:out-octets
   #:flush-output-buffer
   #:*out-stream*)
  (:export
   #:*si-options*
   #:*human-options*
   #:finish-du-config
   #:*time-style-args*
   #:time-style-format
   #:parse-depth
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:human-readable
   #:parse-block-size
   #:parse-threshold
   #:format-time
   #:duinfo
   #:make-duinfo
   #:duinfo-add
   #:stat-entry
   #:excluded-file-name-p
   #:du-config
   #:make-du-config
   #:run
   #:duinfo-size
   #:duinfo-inodes
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here
