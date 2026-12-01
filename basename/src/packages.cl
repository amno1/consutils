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

(defpackage #:basename.cli
  (:nicknames #:basename)
  (:use #:cl #:basename.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:program-usage-failure
   #:usage-failure
   #:*invocation-name*
   #:write-name-lines
   #:listing-quoting-style
   #:quote-arg
   #:with-cli-args
   #:print-version-info)
  (:import-from #:basename.api
   #:cstr
   #:cstring
   #:with-cstrings)
  (:export
   #:basename
   #:base-name
   #:strip-suffix
   #:strip-trailing-slashes
   #:output-basename
   #:basename-batch
   #:basename-config
   #:make-basename-config
   #:basename-config-names
   #:basename-config-suffix
   #:basename-config-multiple
   #:basename-config-zero
   #:parse-cli-args
   #:print-help
   #:print-version
   #:shell-quote
   #:needs-shell-quote-p
   #:main))

;;; packages.cl ends here
