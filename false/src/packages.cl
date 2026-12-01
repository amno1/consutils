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

(defpackage #:false.cli
  (:nicknames #:false)
  (:use #:cl #:false.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:write-all
   #:print-version-info)
  (:import-from #:false.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:strerror)
  (:export
   #:+exit-failure+
   #:classify-args
   #:false-config
   #:make-false-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
