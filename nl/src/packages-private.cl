;;; packages-private.cl -- internal packages of nl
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

(defpackage #:nl.api
  (:use #:cl)
  (:import-from #:cons-re
   #:compile-regexp
   #:make-regexp-registers
   #:search-sap
   #:simd-find-u8-sap-backward
   #:simd-find-all-u8-sap)
  (:import-from #:conslib.common
   #:%free)
  (:import-from #:conslib.io
   #:%memcpy
   #:alloc-pages
   #:full-write
   #:stream-fd-lines)
  (:export
   #:numberer
   #:make-numberer
   #:numberer-header
   #:numberer-body
   #:numberer-footer
   #:numberer-start
   #:numberer-increment
   #:numberer-join
   #:numberer-renumber
   #:numberer-format
   #:numberer-width
   #:numberer-separator
   #:numberer-delimiter
   #:compile-style
   #:section-delimiter
   #:start-numbering
   #:stop-numbering
   #:number-fd))

;;; NL.DRIVER is private and exports nothing.  It holds the code for the
;;; command line and for the Lisp functions.
(defpackage #:nl.driver
  (:use #:cl #:nl.api)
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
