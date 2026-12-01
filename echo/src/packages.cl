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

(defpackage #:echo.cli
  (:nicknames #:echo)
  (:use #:cl #:echo.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:system-octets
   #:write-octets
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:echo.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:strerror)
  (:export
   #:interpret-escapes
   #:parse-cli-args
   #:echo-config
   #:make-echo-config
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
