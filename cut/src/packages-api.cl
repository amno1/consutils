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

(defpackage #:cut.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:cstring
   #:errno
   #:fpopcount
   #:ftzcnt
   #:%posix-fadvise
   #:%pread
   #:%read
   #:%free
   #:fd-status
   #:file-status-dev
   #:file-status-ino
   #:file-status-mode
   #:file-status-size)
  (:import-from #:cons-re
   #:%load-8
   #:%broadcast-8
   #:%mask-8=
   #:%nonascii-mask-8
   #:regex-simd-width
   #:simd-find-literal-sap-forward
   #:utf8-decode-sap)
  (:import-from #:conslib.io
   #:+posix-fadv-sequential+
   #:alloc-pages
   #:full-pread
   #:full-write)
  (:export
   #:list-error
   #:list-error-text
   #:parse-range-list
   #:complement-ranges
   #:cut-plan
   #:make-cut-plan
   #:make-outbuf
   #:free-outbuf
   #:with-outbuf
   #:outbuf-flush
   #:outbuf-error
   #:single-char-bytes-p
   #:simd-tier
   #:cons-re-simd-safe-p
   #:simd-available-p
   #:cut-fd
   #:cut-fd-parallel
   #:cut-octets))

;;; packages-api.cl ends here
