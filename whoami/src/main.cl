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

(in-package #:whoami.driver)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("whoami")
  (multiple-value-bind (operands terminal)
      (parse-standard-args (rest sb-ext:*posix-argv*))
    (declare (type list operands))
    (with-help-and-version terminal
      ;; RUN reports this itself, for library users; the program words it as
      ;; GNU does, with the names it was started by.
      (if operands
          (program-usage-failure "extra operand ~a"
                                 (quote-arg (first operands)))
          (run operands)))))

;;; main.cl ends here
