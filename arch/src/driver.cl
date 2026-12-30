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

;;; Driver for arch.

;;; Code:

(in-package #:arch.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config &key (out-fd 1))
  "Execute arch according to CONFIG; returns the exit status."
  (declare (ignore config))
  (multiple-value-bind (machine err) (machine-architecture)
    (when err
      (diag "cannot get system name: ~a" (strerror err))
      (return-from run 1))
    (let ((werr (write-all out-fd (format nil "~a~%" machine))))
      (cond (werr (diag "write error: ~a" (strerror werr)) 1)
            (t 0)))))

;;; driver.cl ends here
