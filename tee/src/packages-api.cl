;;; packages-api.cl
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
   #:tee-exit))

;;; packages-api.cl ends here
