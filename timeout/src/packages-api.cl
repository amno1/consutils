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

(defpackage #:timeout.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:+clock-realtime+
   #:signal-number
   #:sig-to-str
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:clear-errno
   #:ignored-at-start-p
   #:c-isdigit-p
   #:quote-arg
   #:with-c-argv
   #:fork-single-threaded
   #:%setlocale
   #:%sigemptyset
   #:%sigaddset
   #:%sigdelset
   #:%sigprocmask
   #:%sigaction
   #:%execvp
   #:%write
   #:write-all
   #:*program-name*
   #:string-bytes
   #:write-string-fd
   #:diag
   #:diag-errno
   #:+lc-all+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:%sigrtmin
   #:%sigrtmax
   #:%sigwaitinfo
   #:%signal
   #:%raise
   #:%timer-create
   #:%timer-settime
   #:%timer-delete
   #:%prctl2
   #:%setrlimit)
  (:import-from #:consutils.duration
   #:parse-duration
   #:dtotimespec)
  (:export
   #:+exit-timedout+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:parse-duration
   #:operand-to-sig
   #:sig-to-str
   #:run-timeout))

;;; packages-api.cl ends here
