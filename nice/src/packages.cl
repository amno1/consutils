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

(defpackage #:nice.cli
  (:nicknames #:nice)
  (:use #:cl #:nice.api)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:with-cstrings
   #:quote-arg
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:maybe-exit
   #:%setlocale
   #:+lc-all+
   #:diag
   #:diag-errno
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:integer-octets
   #:*out*
   #:out-byte
   #:out-octets
   #:flush-output-buffer
   #:with-help-and-version)
  (:import-from #:nice.api
   #:+nzero+)
  (:export
   #:parse-adjustment
   #:get-niceness
   #:adjust-niceness
   #:exec-command
   #:spawn-nice
   #:nice-config
   #:make-nice-config
   #:nice-config-action
   #:nice-config-adjustment
   #:nice-config-command
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
