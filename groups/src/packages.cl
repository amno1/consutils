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
   #:*invocation-name*
   #:define-main
   #:parse-standard-args
   #:cstr
   #:diag
   #:diag-errno
   #:quote-arg
   #:lookup-pwuid
   #:user-entry-gid
   #:order-group-ids
   #:*out*
   #:out-name
   #:print-version-info
   #:with-help-and-version)
  (:export
   #:group-name
   #:group-label
   #:group-ids
   #:lookup-user
   #:process-groups
   #:user-groups
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
