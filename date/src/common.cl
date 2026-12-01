;;; common.cl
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

;;; Commentary:

;;; Foreign bindings (clock_gettime, clock_getres, clock_settime, stat,
;;; localtime_r, gmtime_r, mktime, timegm, tzset, strftime, setlocale,
;;; nl_langinfo, write), output helpers, and diagnostics for date.

;;; Code:

(in-package :date.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *invocation-name* "date"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(defconstant +clock-realtime+ 0)
(defconstant +lc-time+ 2)
(defconstant +lc-all+ 6)
(defconstant +nl-date-fmt+ #x2006c)

(defconstant +sizeof-timespec+ 16)
(defconstant +sizeof-tm+ 56)
(defconstant +sizeof-stat+ 144)

(declaim (inline %clock-gettime))
(sb-alien:define-alien-routine ("clock_gettime" %clock-gettime) sb-alien:int
  (clk-id sb-alien:int)
  (tp sb-sys:system-area-pointer))

(declaim (inline %clock-getres))
(sb-alien:define-alien-routine ("clock_getres" %clock-getres) sb-alien:int
  (clk-id sb-alien:int)
  (res sb-sys:system-area-pointer))

(declaim (inline %clock-settime))
(sb-alien:define-alien-routine ("clock_settime" %clock-settime) sb-alien:int
  (clk-id sb-alien:int)
  (tp sb-sys:system-area-pointer))

(declaim (inline %gmtime-r))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("gmtime_r" %gmtime-r)
      sb-sys:system-area-pointer
    (timep sb-sys:system-area-pointer)
    (result sb-sys:system-area-pointer)))

(declaim (inline %mktime))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("mktime" %mktime) sb-alien:long
    (tm sb-sys:system-area-pointer)))

(declaim (inline %timegm))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("timegm" %timegm) sb-alien:long
    (tm sb-sys:system-area-pointer)))

(declaim (inline %nl-langinfo))
(sb-alien:define-alien-routine ("nl_langinfo" %nl-langinfo) sb-alien:c-string
  (item sb-alien:int))

(declaim
         (ftype (function (string) (values simple-string &optional))
                quotef-arg))

(defun quotef-arg (string)
  "gnulib's quotef(): shell-escape quoting style (unquoted for plain paths)."
  (let* ((string (cstr string))
         (special (or (zerop (length string))
                     (case (char string 0) ((#\~ #\#) t))
                     (loop for c across string
                           thereis (or (<= (char-code c) 32)
                                       (>= (char-code c) 127)
                                       (find c "!\"$&'()*;<=>?[\\^`|"))))))
    (if special
        (quote-arg string)
        string)))

;;; common.cl ends here
