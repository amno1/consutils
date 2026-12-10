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

(defpackage #:chroot.cli
  (:nicknames #:chroot)
  (:use #:cl #:chroot.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:lookup-pwuid
   #:user-entry-name
   #:user-entry-gid
   #:print-version-info
   #:usage-fail
   #:write-try-help)
  (:import-from #:chroot.api
   #:cstr
   #:cstring
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:diag-errno)
  (:export
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:is-root-p
   #:parse-user-spec
   #:parse-additional-groups
   #:user-groups
   #:apply-setgroups
   #:exec-command
   #:find-chroot-program
   #:spawn-chroot
   #:chroot-config
   #:make-chroot-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
