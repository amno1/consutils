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

(defpackage #:stat.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:octal-digit-char-p)
  (:import-from #:consutils.common
   #:+at-fdcwd+
   #:+at-symlink-nofollow+
   #:+s-ifmt+
   #:+s-ififo+
   #:+s-ifchr+
   #:+s-ifdir+
   #:+s-ifblk+
   #:+s-ifreg+
   #:+s-iflnk+
   #:+s-ifsock+
   #:with-file-status
   #:st-dev
   #:st-ino
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:parse-mount-line
   #:strerror
   #:clear-errno
   #:quote-arg
   #:quoteaf-arg
   #:quote-string
   #:match-quoting-style
   #:byte-string
   #:sap-byte-string
   #:c-escape-byte
   #:%free
   #:%open
   #:%close
   #:%stat
   #:%tzset
   #:%localtime-r
   #:%strftime
   #:%setlocale
   #:%localeconv
   #:%write
   #:*out-stream*
   #:write-all
   #:*program-name*
   #:string-bytes
   #:group-digits
   #:write-string-fd
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:lookup-pwuid
   #:lookup-grgid
   #:dir-name
   #:readlink-string
   #:cached-decimal-point
   #:+lc-all+
   #:u32
   #:u64
   #:s64
   #:+int-max+
   #:octets
   #:default-quoting-style
                  #:+exit-failure+)
  (:import-from #:consutils.selinux
   #:selinux-enabled-p
   #:file-context)
  (:import-from #:consutils.util
   #:out-flush
   #:out-push-byte
   #:out-push-string)
  (:export
   #:statx-info
   #:statx-info-mode
   #:statfs-info
   #:query-statx
   #:query-statfs
   #:human-access
   #:file-type-string
   #:human-fstype
   #:human-time
   #:+exit-failure+
   #:+s-ifblk+
   #:+s-ifchr+
   #:+s-ifmt+
   #:format-to-mask
   #:default-format
   #:with-run-caches
   #:print-formatted
   #:out-flush
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here
