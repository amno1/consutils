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

(defpackage #:pwd.cli
  (:nicknames #:pwd)
  (:use #:cl #:pwd.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:*invocation-name*
   #:print-version-info
   #:define-main
   #:write-names
   #:diag
   #:usage-failure
   #:with-cli-args
   #:with-help-and-version
   #:%setlocale
   #:+lc-all+
   #:+exit-failure+)
  (:export
   #:logical-getcwd
   #:valid-logical-path-p
   #:physical-getcwd
   #:robust-getcwd
   #:current-directory
   #:run
   #:print-help
   #:print-version
   #:pwd-config
   #:make-pwd-config
   #:pwd-config-action
   #:pwd-config-logical
   #:pwd-config-extra-args
   #:parse-cli-args
   #:main))

;;; packages.cl ends here
