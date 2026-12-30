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

(defpackage #:pathchk.api
  (:use #:cl)
  (:import-from #:character-classes
   #:word-char-p)
  (:import-from #:conslib.common
   #:cstring
   #:errno
   #:with-cstrings
   #:clear-errno
   #:quoteaf-arg
   #:quotef-arg
   #:with-file-status
   #:%pathconf
   #:%mbrlen
   #:system-octets
   #:system-length
   #:quote-string
   #:quote-arg
   #:diag
   #:diag-errno)
  (:export
   #:validate-file-name))

;;; The package PATHCHK.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:pathchk.driver
  (:use #:cl #:pathchk.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:%setlocale
   #:+lc-all+
   #:+exit-failure+
   #:with-help-and-version))

;;; packages-private.cl ends here
