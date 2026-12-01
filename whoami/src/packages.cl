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

(defpackage #:whoami.cli
  (:nicknames #:whoami)
  (:use #:cl #:whoami.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:*program-name*
   #:strerror
   #:write-names
   #:usage-fail
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:parse-standard-args
   #:print-version-info
   #:write-try-help
   #:with-help-and-version)
  (:import-from #:whoami.api
   #:cstr
   #:cstring
   #:with-cstrings)
  (:export
   #:current-user-name
   #:effective-uid
   #:user-name-by-uid
   #:quote-auto
   #:needs-shell-quote-p
   #:run
   #:try-help
   #:print-help
   #:print-version
   #:usage-failure
   #:main))

;;; packages.cl ends here
