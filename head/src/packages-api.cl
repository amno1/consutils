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
   #:fd-mode
   #:file-status-mode
   #:file-status-size
   #:mode-type-p
   #:+s-ifreg+)
  (:import-from #:conslib.io
   #:alloc-pages
   #:full-write
   #:copy-plain
   #:+page-size+)
  (:import-from #:conslib.lastn
   #:last-lines-offset
   #:make-holdback
   #:holdback-read
   #:holdback-release
   #:holdback-finish
   #:holdback-free)
  (:import-from #:cons-re
   #:simd-find-nth-u8-sap-forward)
  (:export
   #:head-fd
   #:*presume-input-pipe*))

;;; packages-api.cl ends here
