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
   #:system-octets
   #:listing-quoting-style
   #:define-main
   #:byte-string
   #:usage-fail
   #:*invocation-name*
   #:*usage-exit-code*
   #:argmatch-message
   #:quote-arg
   #:usage-failure
   #:with-cli-args
   #:print-version-info)
  (:import-from #:printenv.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:+exit-failure+
   #:+exit-trouble+
   #:diag
   #:strerror
   #:string-bytes
   #:to-octets
   #:write-all)
  (:export
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:lookup-variable
   #:format-entry
   #:printenv-config
   #:make-printenv-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
