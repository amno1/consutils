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

(defpackage #:factor.cli
  (:nicknames #:factor)
  (:use #:cl #:factor.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:*invocation-name*
   #:maybe-exit
   #:quote-arg
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:factor.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%isatty
   #:%read
   #:*program-name*
   #:diag
   #:diag-errno
   #:errno
   #:write-string-fd)
  (:export
   #:parse-positive-integer
   #:prime-p
   #:factorize
   #:format-factors-line
   #:factor-config
   #:make-factor-config
   #:factor-config-action
   #:factor-config-exponents-p
   #:factor-config-debug-p
   #:factor-config-operands
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
