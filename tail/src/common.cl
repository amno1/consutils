;;; common.cl -- the system calls tail needs to watch files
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

;;; Code:

(in-package #:tail.driver)

(declaim (optimize (speed 3) (safety 1)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("fstatfs" %fstatfs) sb-alien:int
    (fd sb-alien:int)
    (buffer sb-sys:system-area-pointer))
  (sb-alien:define-alien-routine ("fcntl" %fcntl) sb-alien:int
    (fd sb-alien:int)
    (command sb-alien:int)
    (argument sb-alien:long)))

;;; common.cl ends here
