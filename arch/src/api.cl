;;; api.cl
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

;;; Machine architecture lookup via uname(2).

;;; Code:

(in-package :arch.api)

(declaim (optimize (speed 3) (safety 1)))

;; &optional says that there are never more than these two values.  Without it
;; the type allows further ones, so a caller could not rely on the count.
(declaim
 (ftype (function ()
                  (values (or null simple-string) (or null errno) &optional))
        machine-architecture))

(defun machine-architecture ()
  "Return (VALUES MACHINE NIL) from uname(2), or (VALUES NIL ERRNO) on failure."
  (multiple-value-bind (names err) (utsname-strings '(:machine))
    (values (first names) err)))

;;; api.cl ends here
