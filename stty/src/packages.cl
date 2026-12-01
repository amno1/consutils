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

(defpackage #:stty.cli
  (:nicknames #:stty)
  (:use #:cl #:stty.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:match-long-option-arg
   #:print-version-info)
  (:import-from #:stty.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%close
   #:%dup2
   #:*invocation-name*
   #:*program-name*
   #:clear-errno
   #:diag
   #:diag-errno
   #:errno
   #:maybe-exit
   #:out-push-string
   #:quotef)
  (:export
   #:+exit-failure+
   #:+tcsanow+
   #:+tcsadrain+
   #:+tcsaflush+
   #:termios-buf
   #:make-termios-buf
   #:read-termios
   #:write-termios
   #:get-window-size
   #:set-window-size
   #:string-to-baud
   #:recover-mode
   #:apply-settings
   #:display-settings
   #:eq-mode
   #:stty-config
   #:make-stty-config
   #:stty-config-action
   #:stty-config-output-type
   #:stty-config-verbose-p
   #:stty-config-recoverable-p
   #:stty-config-noargs-p
   #:stty-config-file-name
   #:stty-config-dev-debug-p
   #:stty-config-settings
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here
