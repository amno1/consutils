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

(defpackage #:stty.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:whitespace-char-p)
  (:import-from #:conslib.util
   #:+einval+
   #:+eoverflow+
   #:out-flush
   #:out-push-byte
   #:out-push-string
   #:quotef
   #:integer-arg)
  (:import-from #:conslib.terminal
   #:change-window-size
   #:get-window-size
   #:screen-columns)
  (:import-from #:conslib.common
   #:write-try-help
   #:u32
   #:cstring
   #:errno
   #:%tcgetattr
   #:%tcsetattr
   #:%cfgetispeed
   #:%cfgetospeed
   #:%cfsetispeed
   #:%cfsetospeed
   #:cstr
   #:with-cstrings
   #:+exit-failure+
   #:+ulong-max+
   #:+uint32-max+
   #:+int-max+
   #:*program-name*
   #:*invocation-name*
   #:*exit-on-error*
   #:*out-stream*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:diag
   #:diag-errno
   #:quote-arg)
  (:export
   #:+exit-failure+
   #:+tcsanow+
   #:+tcsadrain+
   #:+tcsaflush+
   #:mode-info
   #:control-info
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
   #:termios-to-octets
   #:*tcsetattr-options*
   #:*device-fd*
   #:out-flush
   #:*program-name*
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; The package STTY.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:stty.driver
  (:use #:cl #:stty.api)
  (:import-from #:conslib.common
   #:cstr
   #:cstring
   #:%close
   #:%dup2
   #:*help-header*
   #:*invocation-name*
   #:clear-errno
   #:define-main
   #:diag
   #:diag-errno
   #:errno
   #:match-long-option-arg
   #:maybe-exit
   #:print-version-info)
  (:import-from #:conslib.util
   #:out-push-string
   #:quotef))

;;; packages-private.cl ends here
