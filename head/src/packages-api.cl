;;; packages-api.cl -- the package of head's copying code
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
   #:holdback-copy)
  (:import-from #:cons-re
   #:simd-find-nth-u8-sap-forward)
  (:export
   #:head-fd
   #:*presume-input-pipe*))

;; What Lisp programs and the REPL use.
(defpackage #:head
  (:use #:cl)
  (:import-from #:conslib.common
   #:strerror)
  (:import-from #:conslib.io
   #:call-with-output-fd)
  (:import-from #:conslib.util
   #:call-with-input-item)
  (:import-from #:conslib.lastn
   #:skip-units
   #:count-units
   #:input-part)
  (:import-from #:head.api
   #:head-fd)
  (:export
   #:head
   #:head-string))

;;; packages-api.cl ends here
