;;; api.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Pure/system call API for unlink:
;;; - UNLINK-FILE — calls unlink(2) on the given pathname. Returns T on
;;;   success, or signals sb-posix:syscall-error on failure.

;;; Code:

(in-package :unlink.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +unlink-success+ 0)
(defconstant +unlink-failure+ 1)

(declaim (inline unlink-file))
(defun unlink-file (path)
  "Call the unlink system function on PATH.
   Returns T on success, or signals SB-POSIX:SYSCALL-ERROR."
  (sb-posix:unlink path)
  t)

;;; api.cl ends here
