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

(defpackage #:runcon.cli
  (:nicknames #:runcon)
  (:use #:cl #:runcon.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:*invocation-name*
   #:maybe-exit
   #:program-usage-failure
   #:quote-arg
   #:print-version-info
   #:with-help-and-version
   #:%setlocale
   #:+lc-all+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:diag
   #:diag-errno)
  (:export
   #:selinux-enabled-p
   #:get-current-context
   #:exec-command
   #:compute-selinux-context
   #:apply-selinux-context
   #:spawn-runcon
   #:runcon-config
   #:make-runcon-config
   #:runcon-config-action
   #:runcon-config-role
   #:runcon-config-type
   #:runcon-config-user
   #:runcon-config-range
   #:runcon-config-compute-trans-p
   #:runcon-config-context
   #:runcon-config-command
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
