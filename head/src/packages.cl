;;; packages.cl -- the package of the head program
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

(defpackage #:head.cli
  (:nicknames #:head)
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
   #:quote-name
   #:quoteaf-arg
   #:diag
   #:strerror
   #:write-string-fd
   #:cstr
   #:with-cstrings)
  (:import-from #:conslib.util
   #:parse-scaled-size)
  (:export
   #:head-config
   #:make-head-config
   #:head-config-files
   #:head-config-count
   #:head-config-delim
   #:head-config-lines
   #:head-config-elide
   #:head-config-headers
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
