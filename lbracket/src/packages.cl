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

(defpackage #:lbracket.cli
  (:nicknames #:lbracket)
  (:use #:cl #:lbracket.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:quote-arg
   #:print-version-info
   #:with-help-and-version
   #:use-byte-output
   #:%setlocale
   #:+lc-all+
   #:maybe-exit)
  (:import-from #:lbracket.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:diag)
  (:export
   #:+exit-true+
   #:+exit-false+
   #:+exit-failure+
   #:eval-test-args
   #:test-config
   #:make-test-config
   #:test-config-mode
   #:test-config-action
   #:test-config-args
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
