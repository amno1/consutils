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

;;; Foreign bindings sb-posix lacks (signals, timers, prctl, setrlimit) and
;;; exit constants for timeout.

;;; Code:

(in-package :timeout.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-timedout+ 124)
(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)

(defconstant +lc-all+ 6)

(defconstant +clock-realtime+ 0)
(defconstant +sig-block+ 0)
(defconstant +sig-unblock+ 1)
(defconstant +sig-setmask+ 2)
(defconstant +sa-restart+ #x10000000)

(defconstant +pr-set-pdeathsig+ 1)
(defconstant +pr-set-dumpable+ 4)
(defconstant +rlimit-core+ 4)

(defconstant +signum-bound+ 64)

(defconstant +sizeof-sigset+ 128)
(defconstant +sizeof-sigaction+ 152)
(defconstant +sizeof-siginfo+ 128)
(defconstant +sizeof-itimerspec+ 32)

(defvar *invocation-name* "timeout"
  "argv[0] as invoked, used in Try '--help' and --help output.")

(declaim (inline %sigrtmin))
(sb-alien:define-alien-routine ("__libc_current_sigrtmin" %sigrtmin)
    sb-alien:int)
(declaim (inline %sigrtmax))
(sb-alien:define-alien-routine ("__libc_current_sigrtmax" %sigrtmax)
    sb-alien:int)

(declaim (inline %sigwaitinfo))
(sb-alien:define-alien-routine ("sigwaitinfo" %sigwaitinfo) sb-alien:int
  (set sb-sys:system-area-pointer)
  (info sb-sys:system-area-pointer))

(declaim (inline %signal))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("signal" %signal) sb-sys:system-area-pointer
    (signum sb-alien:int)
    (handler sb-sys:system-area-pointer)))

(declaim (inline %raise))
(sb-alien:define-alien-routine ("raise" %raise) sb-alien:int
  (sig sb-alien:int))

(declaim (inline %timer-create))
(sb-alien:define-alien-routine ("timer_create" %timer-create) sb-alien:int
  (clockid sb-alien:int)
  (sevp sb-sys:system-area-pointer)
  (timerid sb-sys:system-area-pointer))

(declaim (inline %timer-settime))
(sb-alien:define-alien-routine ("timer_settime" %timer-settime) sb-alien:int
  (timerid sb-sys:system-area-pointer)
  (flags sb-alien:int)
  (new-value sb-sys:system-area-pointer)
  (old-value sb-sys:system-area-pointer))

(declaim (inline %timer-delete))
(sb-alien:define-alien-routine ("timer_delete" %timer-delete) sb-alien:int
  (timerid sb-sys:system-area-pointer))

(declaim (inline %prctl2))
(sb-alien:define-alien-routine ("prctl" %prctl2) sb-alien:int
  (op sb-alien:int)
  (arg2 sb-alien:unsigned-long))

(declaim (inline %setrlimit))
(sb-alien:define-alien-routine ("setrlimit" %setrlimit) sb-alien:int
  (resource sb-alien:int)
  (rlim sb-sys:system-area-pointer))

;;; common.cl ends here
