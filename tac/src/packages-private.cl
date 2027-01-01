;;; packages-private.cl -- the packages that only tac uses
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

;;; Code:

(in-package #:cl-user)

(defpackage #:tac.api
  (:use #:cl)
  (:import-from #:cons-re
   #:compile-regexp
   #:make-regexp-registers
   #:search-sap
   #:simd-find-all-u8-sap)
  (:import-from #:conslib.common
   #:%relocate-fd-above-2
   #:errno
   #:octets
   #:fd-status
   #:file-status-mode
   #:file-status-size
   #:file-type-p
   #:mode-type-p
   #:+s-ifdir+
   #:+s-ifreg+)
  (:import-from #:conslib.io
   #:copy-descriptor
   #:outbuf
   #:make-outbuf
   #:free-outbuf
   #:outbuf-flush
   #:outbuf-error
   #:outbuf-put-span)
  (:export
   #:reverser
   #:make-string-reverser
   #:make-regexp-reverser
   #:start-reversing
   #:reverse-fd
   #:finish-reversing
   #:stop-reversing))

;;; TAC.DRIVER is private and exports nothing.  It holds the code for the
;;; command line and for the Lisp functions.
(defpackage #:tac.driver
  (:use #:cl #:tac.api)
  (:import-from #:cons-re
   #:invalid-regexp
   #:invalid-regexp-message)
  (:import-from #:conslib.common
   #:*help-header*
   #:*invocation-name*
   #:define-main
   #:with-help-and-version
   #:with-cli-args
   #:print-version-info
   #:quote-arg
   #:quotef-arg
   #:diag
   #:strerror
   #:system-octets
   #:utf8-locale-p
   #:write-try-help
   #:with-cstrings)
  (:import-from #:conslib.util
   #:close-input-or-throw))

;;; packages-private.cl ends here
