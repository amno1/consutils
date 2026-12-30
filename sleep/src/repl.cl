;;; repl.cl -- sleep as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:sleep.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun sleep:sleep (&rest intervals)
  "Pause execution for the sum of INTERVALS (numbers or GNU duration strings
like \"0.5s\", \"2m\", \"1h\"). Returns T."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((total 0.0d0))
    (dolist (arg intervals)
      (if (numberp arg)
          (progn
            (when (< arg 0) (error "sleep: invalid negative interval ~s" arg))
            (incf total (coerce arg 'double-float)))
          (let ((secs (sleep.api:parse-duration (princ-to-string arg))))
            (unless secs
              (error "sleep: invalid time interval ~s" arg))
            (incf total secs))))
    (let ((err (sleep.api:xnanosleep total)))
      (when err
        (error "sleep: cannot read realtime clock: ~a"
               (conslib.common:strerror err))))
    t))

;;; repl.cl ends here
