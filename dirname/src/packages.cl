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

(defpackage #:dirname.cli
  (:nicknames #:dirname)
  (:use #:cl #:dirname.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:program-usage-failure
   #:usage-failure
   #:*invocation-name*
   #:write-name-lines
   #:listing-quoting-style
   #:with-cli-args
   #:print-version-info)
  (:import-from #:dirname.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:path-separator-p)
  (:export
   #:dirname
   #:dir-len
   #:last-component-start
   #:output-dirname
   #:dirname-batch
   #:dirname-config
   #:make-dirname-config
   #:dirname-config-names
   #:dirname-config-zero
   #:parse-cli-args
   #:print-help
   #:print-version
   #:shell-quote
   #:needs-shell-quote-p
   #:main))

;;; packages.cl ends here
