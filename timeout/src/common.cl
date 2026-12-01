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

;;; common.cl ends here
