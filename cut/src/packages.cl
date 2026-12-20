;;; packages.cl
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

(defpackage #:cut.cli
  (:nicknames #:cut)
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
  (:export
   #:cut-config
   #:make-cut-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
