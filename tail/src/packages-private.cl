;;; packages-private.cl -- the package of the code that prints the last part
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

(defpackage #:tail.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:errno
   #:index
   #:%read
   #:%free
   #:fd-status
   #:file-status
   #:file-status-dev
   #:file-status-ino
   #:file-status-mode
   #:file-status-size
   #:file-status-blksize
   #:seek
   #:mode-type-p
   #:+s-ifreg+
   #:+s-ifchr+
   #:+s-ifblk+)
  (:import-from #:conslib.io
   #:alloc-pages
   #:full-write
   #:copy-descriptor
   #:+page-size+)
  (:import-from #:conslib.lastn
   #:last-lines-offset
   #:*presume-input-pipe*
   #:holdback-copy)
  (:import-from #:cons-re
   #:simd-find-nth-u8-sap-forward)
  (:export
   #:tail-fd
   #:dump
   #:+largest-count+
   #:*presume-input-pipe*))

;;; The package TAIL.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:tail.driver
  (:use #:cl #:tail.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:*invocation-name*
   #:define-main
   #:usage-failure
   #:with-help-and-version
   #:with-cli-args
   #:print-version-info
   #:ignored-at-start-p
   #:argmatch
   #:argmatch-message
   #:program-usage-failure
   #:quote-arg
   #:quote-name
   #:quoteaf-arg
   #:diag
   #:strerror
   #:errno
   #:index
   #:seek
   #:fd-status
   #:path-status
   #:file-status
   #:file-status-dev
   #:file-status-ino
   #:file-status-mode
   #:file-status-size
   #:file-status-mtime-sec
   #:file-status-mtime-nsec
   #:file-type-p
   #:process-exists-p
   #:%isatty
   #:mode-type-p
   #:+s-ifreg+
   #:+s-ififo+
   #:+s-ifsock+
   #:+s-ifchr+
   #:+s-iflnk+
   #:poll-two
   #:+pollin+
   #:%raise
   #:%open
   #:%close
   #:dir-len
   #:last-component-start
   #:system-string
   #:cstr
   #:with-cstrings)
  (:import-from #:conslib.io
   #:full-write)
  (:import-from #:conslib.util
   #:parse-scaled-size
   #:parse-count
   #:write-file-header))

;;; packages-private.cl ends here
