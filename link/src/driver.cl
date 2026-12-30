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

;;; Driver for link.

;;; Code:

(in-package #:link.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (operands)
  "Link the two OPERANDS; returns 0 on success, +EXIT-FAILURE+ on failure."
  (destructuring-bind (file1 file2) operands
    (let ((err (link-file file1 file2)))
      (cond
        (err
         (diag-errno err "cannot create link ~a to ~a"
                     (quoteaf-arg file2) (quoteaf-arg file1))
         +exit-failure+)
        (t 0)))))

;;; driver.cl ends here
