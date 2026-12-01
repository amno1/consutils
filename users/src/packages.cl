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

(defpackage #:users.cli
  (:nicknames #:users)
  (:use #:cl #:users.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:*copyright-header*
   #:define-main
   #:*invocation-name*
   #:usage-fail
   #:program-usage-failure
   #:quote-arg
   #:usage-failure
   #:parse-standard-args)
  (:import-from #:users.api
   #:cstr
   #:cstring
   #:with-cstrings)
  (:export
   #:utmp-entry
   #:+user-process+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:extract-trimmed-name
   #:collect-user-names
   #:quote-auto
   #:needs-shell-quote-p
   #:list-entries-users
   #:users-driver
   #:parse-cli-args
   #:print-help
   #:print-version
   #:main))

;;; packages.cl ends here
