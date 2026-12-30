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

(defpackage #:du.api
  (:use #:cl)
  (:import-from #:character-classes
   #:ascii-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:whitespace-char-p)
  (:import-from #:conslib.common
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
   #:system-string
   #:name-external-format
   #:sap-byte-string
   #:cached-decimal-point
   #:group-digits
   #:errno
   #:clear-errno
   #:cstring
   #:cstr
   #:with-cstrings
   #:*quoting-styles*
   #:match-quoting-style
   #:quote-string
   #:quoteaf-arg
   #:quotef-arg
   #:%isatty
   #:%tzset
   #:%localtime-r
   #:%fnmatch
   #:%read
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:argmatch
   #:u64
   #:s64
   #:+sizeof-tm+
   #:write-time-format
   #:st-dev
   #:st-ino
   #:st-mode
   #:st-size
   #:st-atime-sec
   #:st-atime-nsec
   #:st-mtime-sec
   #:st-mtime-nsec
   #:+s-ifmt+
   #:+s-ifdir+
   #:+s-ifreg+
   #:+s-iflnk+
   #:parse-mount-line
   #:*out*
   #:out-byte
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
   #:exit-error-code

   ;; For du.driver.
   #:du-config-all
   #:du-config-apparent-size
   #:du-config-block-size
   #:du-config-count-links
   #:du-config-excludes
   #:du-config-files
   #:du-config-files0-from
   #:du-config-human-opts
   #:du-config-inodes
   #:du-config-max-depth
   #:du-config-max-depth-specified
   #:du-config-null-terminate
   #:du-config-one-file-system
   #:du-config-separate-dirs
   #:du-config-show-time
   #:du-config-summarize
   #:du-config-symlink-mode
   #:du-config-threshold
   #:du-config-time-format
   #:du-config-time-style
   #:du-config-time-type
   #:du-config-total))

;;; The package DU.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:du.driver
  (:use #:cl #:du.api)
  (:import-from #:character-classes
   #:whitespace-char-p)
  (:import-from #:conslib.common
   #:argmatch-message
   #:*help-header*
   #:cstr
   #:cstring
   #:%setlocale
   #:+lc-all+
   #:define-main
   #:program-usage-failure
   #:usage-failure
   #:read-all-fd
   #:system-string
   #:*invocation-name*
   #:diag
   #:diag-errno
   #:with-cli-args
   #:quote-arg
   #:quotef-arg
   #:print-version-info
   #:argmatch
   #:try-help-and-exit)
  (:import-from #:du.api
   #:du-config-all
   #:du-config-apparent-size
   #:du-config-block-size
   #:du-config-count-links
   #:du-config-excludes
   #:du-config-files
   #:du-config-files0-from
   #:du-config-human-opts
   #:du-config-inodes
   #:du-config-max-depth
   #:du-config-max-depth-specified
   #:du-config-null-terminate
   #:du-config-one-file-system
   #:du-config-separate-dirs
   #:du-config-show-time
   #:du-config-summarize
   #:du-config-symlink-mode
   #:du-config-threshold
   #:du-config-time-format
   #:du-config-time-style
   #:du-config-time-type
   #:du-config-total))

;;; packages-private.cl ends here
