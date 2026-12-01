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

(defpackage #:unlink.cli
  (:nicknames #:unlink)
  (:use #:cl #:unlink.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:usage-fail
   #:*invocation-name*
   #:program-usage-failure
   #:quote-arg
   #:parse-standard-args
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:unlink.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:path-separator-p)
  (:export
   #:unlink-file
   #:+unlink-success+
   #:+unlink-failure+
   #:unlink-driver
   #:parse-cli-args
   #:print-help
   #:print-version
   #:shell-quote
   #:needs-shell-quote-p
   #:main))

;;; packages.cl ends here
