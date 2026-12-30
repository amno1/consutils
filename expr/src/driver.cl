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

;;; Driver for expr.

;;; Code:

(in-package #:expr.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config)
  "Evaluate expression in CONFIG, print result, and return exit status (0, 1,
or 3)."
  (let* ((val (evaluate-expr (expr-config-tokens config)))
         (null-p (expr-value-null-p val))
         (str (expr-value-to-string val))
         (*out* (make-array 256 :element-type '(unsigned-byte 8)
                                :adjustable t :fill-pointer 0)))
    (out-octets (system-octets str))
    (out-byte 10)
    (let ((werr (flush-output-buffer 1)))
      (when werr
        (diag-errno werr "write error")
        (return-from run +exit-failure+)))
    (if null-p +exit-false+ 0)))

;;; driver.cl ends here
