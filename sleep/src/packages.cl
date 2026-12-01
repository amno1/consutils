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

(defpackage #:sleep.cli
  (:nicknames #:sleep)
  (:use #:cl #:sleep.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:*invocation-name*
   #:define-main
   #:diag
   #:diag-errno
   #:parse-standard-args
   #:program-usage-failure
   #:print-version-info
   #:quote-arg
   #:write-try-help
   #:with-help-and-version
   #:%setlocale
   #:+lc-all+
   #:+exit-failure+)
  (:import-from #:sleep.api
   #:dtimespec-bound)
  (:export
   #:parse-duration
   #:xnanosleep
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
