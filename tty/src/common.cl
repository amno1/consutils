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

;;; The exit statuses of tty.

;;; Code:

(in-package :tty.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-stdin-not-tty+ 1)
(defconstant +exit-usage+ 2)
(defconstant +exit-write-error+ 3)
(defconstant +exit-ttyname-failure+ 4)

;;; common.cl ends here
