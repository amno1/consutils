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

;;; Foreign bindings (setlocale, strtod, nanosleep, pause, __errno_location),
;;; exit codes, diagnostics, and quoting helpers for sleep.

;;; Code:

(in-package :sleep.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-failure+ 1)
(defconstant +lc-all+ 6)
(defconstant +time-t-max+ 9223372036854775807)

(defvar *invocation-name* "sleep"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(declaim (inline %nanosleep))
(sb-alien:define-alien-routine ("nanosleep" %nanosleep) sb-alien:int
  (req sb-sys:system-area-pointer)
  (rem sb-sys:system-area-pointer))

;;; common.cl ends here
