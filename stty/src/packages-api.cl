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
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:whitespace-char-p)
  (:import-from #:consutils.util
   #:+einval+
   #:+eoverflow+
   #:out-flush
   #:out-push-byte
   #:out-push-string
   #:quotef
   #:%parse-xstrtoul-base0
   #:integer-arg)
  (:import-from #:consutils.terminal
   #:change-window-size
   #:isatty-p
   #:get-window-size
   #:%xstrtol-columns
   #:screen-columns)
  (:import-from #:consutils.common
   #:%close
   #:%dup2
   #:write-try-help
   #:u32
                  #:cstring
                  #:errno
                  #:cstr
                  #:with-cstrings
                  #:strerror
                  #:clear-errno
                  #:+exit-success+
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
                  #:%getenv
                  #:maybe-exit
                  #:write-string-fd
                  #:diag
                  #:diag-errno
                  #:quote-arg)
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
   #:*device-fd*
   #:out-flush
   #:*program-name*
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here
