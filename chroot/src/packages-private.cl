;;; packages-private.cl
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

(defpackage #:chroot.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:whitespace-char-p)
  (:import-from #:conslib.common
   #:%free
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:quote-arg
   #:spawn-process
   #:+spawn-reset-signals+
   #:exec-command
   #:split-string
   #:%setgroups
   #:%canonicalize-file-name
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:diag-errno
   #:lookup-pwnam
   #:lookup-grnam
   #:path-status
   #:file-status-mode
   #:mode-type-p
   #:+s-ifreg+
   #:user-entry-uid
   #:user-entry-gid
   #:group-entry-gid
   #:user-groups
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+)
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

   ;; For chroot.driver.
   #:cstr
   #:cstring
   #:*invocation-name*
   #:*program-name*
   #:diag
   #:diag-errno))

;;; The package CHROOT.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:chroot.driver
  (:use #:cl #:chroot.api)
  (:import-from #:conslib.common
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
   #:diag-errno))

;;; packages-private.cl ends here
