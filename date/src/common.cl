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

;;; Constants and the named output formats.

;;; Code:

(in-package :date.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +nl-date-fmt+ #x2006c)

(defparameter *iso-specs*
  '(("hours"    . "%Y-%m-%dT%H%:z")
    ("minutes"  . "%Y-%m-%dT%H:%M%:z")
    ("date"     . "%Y-%m-%d")
    ("seconds"  . "%Y-%m-%dT%H:%M:%S%:z")
    ("ns"       . "%Y-%m-%dT%H:%M:%S,%N%:z"))
  "The formats of --iso-8601.")

(defparameter *rfc-3339-specs*
  '(("date"     . "%Y-%m-%d")
    ("seconds"  . "%Y-%m-%d %H:%M:%S%:z")
    ("ns"       . "%Y-%m-%d %H:%M:%S.%N%:z"))
  "The formats of --rfc-3339.")

(defparameter *rfc-email-format* "%a, %d %b %Y %H:%M:%S %z"
  "The format of --rfc-email.")

;;; common.cl ends here
