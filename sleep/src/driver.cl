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

;;; Driver for sleep.

;;; Code:

(in-package :sleep)

(declaim (optimize (speed 3) (safety 1)))

(defun run (intervals)
  "Validate the strings INTERVALS, sum them and sleep; return 0 or 1."
  ;; The operands are a list of any length.
  (declare (type list intervals))
  (let ((seconds 0.0d0)
        (ok t))
    (declare (type double-float seconds))
    (when (null intervals)
      (program-usage-failure "missing operand"))
    (sb-int:with-float-traps-masked (:overflow :underflow :invalid
                                               :divide-by-zero :inexact)
      (dolist (arg intervals)
        (let ((s (parse-duration arg)))
          (if s
              ;; Rounded up again for every operand, the first too, as GNU does.
              (setf seconds (dtimespec-bound (+ seconds s) 0))
              (progn
                (diag "invalid time interval ~a" (quote-arg arg))
                (setf ok nil))))))
    (unless ok
      (write-try-help)
      (return-from run +exit-failure+))
    (let ((err (xnanosleep seconds)))
      (when err
        (diag-errno err "cannot read realtime clock")
        (return-from run +exit-failure+)))
    0))

;;; driver.cl ends here
