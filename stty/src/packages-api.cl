;;; packages-api.cl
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
  (:import-from #:consutils.util
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:clear-errno
   #:c-isspace-p
   #:c-isdigit-p
   #:+exit-success+
   #:+exit-failure+
   #:+einval+
   #:+eoverflow+
   #:+ulong-max+
   #:+uint32-max+
   #:+int-max+
   #:*program-name*
   #:*invocation-name*
   #:*exit-on-error*
   #:*out-stream*
   #:exit-error
   #:exit-error-code
   #:%getenv
   #:maybe-exit
   #:write-string-fd
   #:out-flush
   #:out-push-byte
   #:out-push-string
   #:diag
   #:diag-errno
   #:quote-arg
   #:quotef
   #:%parse-xstrtoul-base0
   #:integer-arg)
  (:import-from #:consutils.terminal
   #:*sizeof-winsize*
   #:+tiocgwinsz+
   #:+tiocswinsz+
   #:%ioctl-ptr
   #:isatty-p
   #:get-window-size
   #:%xstrtol-columns
   #:screen-columns)
  (:import-from #:consutils.common
   #:%close
   #:%dup2)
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
   #:termios-to-octets
   #:*tcsetattr-options*
   #:out-flush
   #:*program-name*
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here
