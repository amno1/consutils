;;; main.cl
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

;;; Entry point.

;;; Code:

(in-package #:hostid.driver)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("hostid")
  (multiple-value-bind (operands terminal)
      (parse-standard-args (rest sb-ext:*posix-argv*))
    (with-help-and-version terminal
      (when operands
        (program-usage-failure "extra operand ~a"
                               (quote-arg (first operands))))
      (run))))

;;; main.cl ends here
