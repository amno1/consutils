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

(defpackage #:yes.cli
  (:nicknames #:yes)
  (:use #:cl #:yes.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:system-octets
   #:usage-fail
   #:usage-failure
   #:parse-standard-args
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:yes.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:errno)
  (:export
   #:build-yes-pattern
   #:build-filled-buffer
   #:run
   #:print-help
   #:print-version
   #:usage-failure
   #:main))

;;; packages.cl ends here
