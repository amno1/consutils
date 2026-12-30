;;; packages-private.cl -- the package of head's copying code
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

(defpackage #:head.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:errno
   #:index
   #:%read
   #:%free
   #:fd-status
   #:seek
   #:file-status-mode
   #:file-status-size
   #:mode-type-p
   #:+s-ifreg+)
  (:import-from #:conslib.io
   #:alloc-pages
   #:full-write
   #:copy-descriptor
   #:+page-size+)
  (:import-from #:conslib.lastn
   #:*presume-input-pipe*
   #:last-lines-offset
   #:holdback-copy
   #:read-through-units)
  (:export
   #:head-fd
   #:*presume-input-pipe*))

;;; The package HEAD.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:head.driver
  (:use #:cl #:head.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:*invocation-name*
   #:define-main
   #:usage-failure
   #:program-usage-failure
   #:with-help-and-version
   #:with-cli-args
   #:print-version-info
   #:quote-arg
   #:quoteaf-arg
   #:diag
   #:strerror
   #:cstr
   #:with-cstrings)
  (:import-from #:conslib.util
   #:parse-count
   #:throw-write-failed
   #:write-header-or-throw
   #:close-input-or-throw
   #:headers-wanted-p))

;;; packages-private.cl ends here
