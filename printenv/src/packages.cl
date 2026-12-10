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

(defpackage #:printenv.cli
  (:nicknames #:printenv)
  (:use #:cl #:printenv.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:*invocation-name*
   #:*program-name*
   #:print-version-info
   #:argmatch-message
   #:usage-fail
   #:usage-failure
   #:with-cli-args
   #:+exit-failure+
   #:listing-quoting-style
   #:system-octets
   #:byte-string
   #:name-external-format
   #:sap-byte-string
   #:string-bytes
   #:*out*
   #:out-octets
   #:out-byte
   #:flush-output-buffer
   #:diag-errno
   #:define-main
   #:with-help-and-version
   #:%setlocale
   #:+lc-all+)
  (:export
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:lookup-variable
   #:format-entry
   #:printenv-config
   #:make-printenv-config
   #:printenv-config-action
   #:printenv-config-null-terminate
   #:printenv-config-quoting-style
   #:printenv-config-variables
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
