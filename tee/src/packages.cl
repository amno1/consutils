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

(defpackage #:tee.cli
  (:nicknames #:tee)
  (:use #:cl #:tee.api)
  (:import-from #:consutils.common
   #:argmatch-message
   #:program-usage-failure
   #:*help-header*
   #:define-main
   #:usage-fail
   #:usage-failure
   #:quote-arg
   #:*invocation-name*
   #:with-cli-args
   #:print-version-info)
  (:import-from #:tee.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:+buffer-size+
   #:diag
   #:errno
   #:job
   #:job-buffer
   #:job-fds
   #:job-live
   #:job-names
   #:job-nfiles
   #:job-pipe-check
   #:job-policy
   #:job-ok
   #:job-pollable
   #:make-job
   #:quote-name
   #:strerror)
  (:export
   #:match-output-error
   #:*output-errors*
   #:copy-read-write
   #:copy-splice
   #:tee-config
   #:make-tee-config
   #:tee-config-files
   #:tee-config-append
   #:tee-config-ignore-interrupts
   #:tee-config-output-error
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main
   #:tee-exit))

;;; packages.cl ends here
