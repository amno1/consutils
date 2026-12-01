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

(defpackage #:pathchk.cli
  (:nicknames #:pathchk)
  (:use #:cl #:pathchk.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:%setlocale
   #:+lc-all+
   #:with-help-and-version)
  (:import-from #:pathchk.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:+exit-failure+
   #:diag)
  (:export
   #:validate-file-name
   #:pathchk-config
   #:make-pathchk-config
   #:pathchk-config-action
   #:pathchk-config-basic-portability-p
   #:pathchk-config-extra-portability-p
   #:pathchk-config-names
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
