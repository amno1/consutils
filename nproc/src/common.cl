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

;;; The libc calls nproc needs, output and diagnostics.

;;; Code:

(in-package :nproc.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *invocation-name* "nproc"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(declaim (inline %sched-getaffinity))
(sb-alien:define-alien-routine ("sched_getaffinity" %sched-getaffinity)
    sb-alien:int
  (pid sb-alien:int)
  (size sb-alien:unsigned-long)
  (mask sb-sys:system-area-pointer))

(declaim (inline %sched-getscheduler))
(sb-alien:define-alien-routine ("sched_getscheduler" %sched-getscheduler)
    sb-alien:int
  (pid sb-alien:int))

(defconstant +sc-nprocessors-conf+ 83)
(defconstant +sc-nprocessors-onln+ 84)

;;; common.cl ends here
