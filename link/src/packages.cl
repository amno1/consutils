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

(defpackage #:link.cli
  (:nicknames #:link)
  (:use #:cl #:link.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:quoteaf-arg
   #:print-version-info
   #:usage-fail
   #:with-help-and-version)
  (:import-from #:link.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*invocation-name*
   #:*program-name*
   #:diag-errno)
  (:export
   #:link-file
   #:link-config
   #:make-link-config
   #:link-config-file1
   #:link-config-file2
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
