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
(uiop:define-package #:tty.cli
  (:nicknames #:tty)
  (:use #:cl)
  (:use-reexport #:tty.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:usage-fail
   #:usage-failure
   #:program-usage-failure
   #:*usage-exit-code*
   #:*invocation-name*
   #:quote-arg
   #:system-octets
   #:diag-errno
   #:with-cli-args
   #:print-version-info)
  (:import-from #:tty.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:diag
   #:strerror
   #:write-all)
  (:export
   #:tty-config
   #:make-tty-config
   #:tty-config-silent
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
