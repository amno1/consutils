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

(defpackage #:groups.cli
  (:nicknames #:groups)
  (:use #:cl #:groups.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:diag-errno
   #:lookup-pwuid
   #:*out*
   #:print-version-info)
  (:import-from #:groups.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:strerror)
  (:export
   #:group-name
   #:lookup-user
   #:process-groups
   #:user-groups
   #:groups-config
   #:make-groups-config
   #:groups-config-operands
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
