;;; packages.cl -- the package of the tail program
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

(defpackage #:tail.cli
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
  (:import-from #:sb-notify
   #:open-notify
   #:close-notify
   #:add-watch
   #:remove-watch
   #:read-events
   #:+in-modify+
   #:+in-attrib+
   #:+in-moved-to+
   #:+in-create+
   #:+in-delete+
   #:+in-delete-self+
   #:+in-move-self+
   #:+in-q-overflow+)
  (:import-from #:conslib.io
   #:full-write)
  (:import-from #:conslib.filesystems
   #:local-filesystem-p)
  (:import-from #:conslib.duration
   #:cl-strtod
   #:xnanosleep)
  (:import-from #:conslib.util
   #:parse-scaled-size
   #:parse-count
   #:write-file-header)
  (:export
   #:tail-config
   #:make-tail-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
