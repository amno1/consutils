;;; repl.cl -- lbracket as Lisp functions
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

(in-package #:lbracket.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun lbracket:test (&rest args)
  "Evaluate a POSIX test expression passed as ARGS. Returns T or NIL."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lbracket.api:*exit-on-error* nil)
         (vec (map 'vector #'princ-to-string (conslib.lisp:operands args))))
    (lbracket.api:eval-test-args vec)))

(defun lbracket:[ (&rest args)
  "Synonym for `test' requiring a trailing \"]\" token."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lbracket.api:*exit-on-error* nil)
         (strs (mapcar #'princ-to-string (conslib.lisp:operands args))))
    (when (or (null strs) (string/= (car (last strs)) "]"))
      (error "[: missing `]'"))
    (lbracket.api:eval-test-args (coerce (butlast strs) 'vector))))

;;; repl.cl ends here
