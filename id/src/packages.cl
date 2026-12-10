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

(defpackage #:id.cli
  (:nicknames #:id)
  (:use #:cl #:id.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:*invocation-name*
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:diag
   #:diag-errno
   #:errno
   #:clear-errno
   #:sap-byte-string
   #:integer-octets
   #:out-name
   #:out-octets
   #:lookup-pwuid
   #:user-entry-gid
   #:*out*
   #:print-version-info)
  (:import-from #:consutils.selinux
   #:selinux-enabled-p
   #:selinux-function
   #:free-context)
  (:export
   #:user-name
   #:group-name
   #:lookup-user-spec
   #:process-groups
   #:user-groups
   #:id-config
   #:make-id-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
