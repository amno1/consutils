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

;;; Output, diagnostics, the exit statuses.

;;; Code:

(in-package :printenv.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-failure+ 1)
(defconstant +exit-trouble+ 2)

(defvar *invocation-name* "printenv"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

;;; common.cl ends here
