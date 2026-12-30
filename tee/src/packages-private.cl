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

(defpackage #:tee.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:fd-mode
   #:mode-type-p
   #:+s-ifblk+
   #:+s-ififo+
   #:+s-ifreg+
   #:errno
   #:strerror
   #:quote-name
   #:%read
   #:diag
   #:argmatch
   #:%tee
   #:poll-two
   #:+pollin+
   #:+pollout+
   #:+pollerr+
   #:+pollhup+
   #:+pollnval+
   #:+pollrdband+)
  (:import-from #:conslib.io
   #:%write
   #:%splice
   #:alloc-pages
   #:set-pipe-size
   #:null-sap)
  (:export
   #:match-output-error
   #:*output-errors*
   #:copy-read-write
   #:copy-splice
   #:isapipe
   #:iopoll-input-ok
   #:tee-exit

   ;; For tee.driver.
   #:job-buffer
   #:job-fds
   #:job-live
   #:job-names
   #:job-nfiles
   #:job-pipe-check
   #:job-policy
   #:job-ok
   #:job-pollable
   #:make-job))

;;; The package TEE.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:tee.driver
  (:use #:cl #:tee.api)
  (:import-from #:conslib.common
   #:argmatch-message
   #:program-usage-failure
   #:*help-header*
   #:define-main
   #:usage-failure
   #:with-help-and-version
   #:quote-arg
   #:quote-name
   #:diag
   #:strerror
   #:%free
   #:*invocation-name*
   #:with-cli-args
   #:print-version-info)
  (:import-from #:tee.api
   #:job-buffer
   #:job-fds
   #:job-live
   #:job-names
   #:job-nfiles
   #:job-pipe-check
   #:job-policy
   #:job-ok
   #:job-pollable
   #:make-job))

;;; packages-private.cl ends here
