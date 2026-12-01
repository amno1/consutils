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

;;; Exit statuses and the file mode bits test asks about.

;;; Code:

(in-package :lbracket.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-true+ 0)
(defconstant +exit-false+ 1)
(defconstant +exit-failure+ 2)

(defconstant +s-isuid+ #o4000)
(defconstant +s-isgid+ #o2000)
(defconstant +s-isvtx+ #o1000)

;;; common.cl ends here
