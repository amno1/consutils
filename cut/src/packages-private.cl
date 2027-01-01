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
   #:seek
   #:file-status-dev
   #:file-status-ino
   #:file-status-mode
   #:file-status-size
   #:mode-type-p
   #:+s-ifreg+
   #:with-boxing)
  (:import-from #:cons-re
   #:simd-find-literal-sap-forward
   #:simd-find-u8-sap-backward
   #:simd-find-u8-sap-forward
   #:utf8-decode-sap)
  (:import-from #:conslib.io
   #:+posix-fadv-sequential+
   #:alloc-pages
   #:full-pread
   #:full-write
   ;; the output buffer
   #:outbuf
   #:make-outbuf
   #:%make-borrowed-outbuf
   #:free-outbuf
   #:with-outbuf
   #:outbuf-flush
   #:outbuf-reserve
   #:outbuf-fd
   #:outbuf-size
   #:outbuf-sap
   #:outbuf-fill
   #:outbuf-error
   #:outbuf-owned-p
   #:outbuf-write-fn
   #:outbuf-put-byte
   #:outbuf-put-span
   #:outbuf-put-octets
   #:%put-byte-inline
   #:%put-octets-inline
   #:%copy-small
   #:%copy-bytes
   #:%memcpy)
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
   #:reset-simd-tier-cache
   #:cut-fd
   #:cut-fd-parallel
   #:cut-octets))

;;; The package CUT.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:cut.driver
  (:use #:cl #:cut.api)
  (:import-from #:conslib.common
   #:cstring
   #:cstr
   #:string-bytes
   #:to-octets
   #:utf8-locale-p
   #:program-usage-failure
   #:argmatch
   #:argmatch-message
   #:*help-header*
   #:define-main
   #:usage-failure
   #:with-help-and-version
   #:quote-name
   #:diag
   #:strerror
   #:*invocation-name*
   #:with-cli-args
   #:print-version-info)
  (:import-from #:conslib.util
   #:close-input-or-throw))

;;; packages-private.cl ends here
