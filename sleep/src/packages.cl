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
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:print-version-info
   #:usage-fail
   #:write-try-help
   #:with-help-and-version)
  (:import-from #:sleep.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:dtimespec-bound
   #:%setlocale
   #:*invocation-name*
   #:*program-name*
   #:+exit-failure+
   #:+lc-all+
   #:diag
   #:diag-errno)
  (:export
   #:parse-duration
   #:xnanosleep
   #:sleep-config
   #:make-sleep-config
   #:sleep-config-action
   #:sleep-config-operands
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
