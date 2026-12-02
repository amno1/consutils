;;; driver.cl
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

;;; Driver for pathchk.

;;; Code:

(in-package :pathchk)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config)
  "Validate all file names in CONFIG; returns 0 if all pass, 1 otherwise."
  (let ((basic (pathchk-config-basic-portability-p config))
        (extra (pathchk-config-extra-portability-p config))
        (ok t))
    (dolist (name (pathchk-config-names config))
      (unless (validate-file-name name basic extra)
        (setf ok nil)))
    (if ok 0 +exit-failure+)))

;;; driver.cl ends here
