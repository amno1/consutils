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

;;; The output-error policy: parsing MODE the way gnulib's argmatch does
;;; (exact match wins, otherwise a unique abbreviation) and the rule that
;;; decides which write errors are reported.

;;; Code:

(in-package :tee.api)

(declaim (optimize (speed 3) (safety 1)))

(defparameter *output-errors*
  '(("warn" . :warn)
    ("warn-nopipe" . :warn-nopipe)
    ("exit" . :exit)
    ("exit-nopipe" . :exit-nopipe))
  "The MODE arguments of --output-error and the policy each one means.
   The default policy, with no --output-error, is :SIGPIPE.")

(defun match-output-error (string)
  "The policy that STRING (a MODE or an abbreviation of one) selects.
   Returns (VALUES POLICY NIL) or (VALUES NIL :INVALID/:AMBIGUOUS)."
  (with-cstrings (string)
    (let ((exact (find-if (lambda (e)
                            (string= string (the cstring (car e))))
                          (the list *output-errors*))))
      (if exact
          (values (cdr exact) nil)
          (let ((candidates (remove-if-not
                             (lambda (entry)
                               (let ((full (the cstring (car entry))))
                                 (and (<= (length string) (length full))
                                      (string= string full
                                               :end2 (length string)))))
                             *output-errors*)))
            (cond ((null candidates) (values nil :invalid))
                  ((cdr candidates)
                   (if (every (lambda (c)
                                (eq (cdr c) (cdr (first candidates))))
                              candidates)
                       (values (cdr (first candidates)) nil)
                       (values nil :ambiguous)))
                  (t (values (cdr (first candidates)) nil))))))))

(defun reportable-error-p (errno policy)
  (declare (type errno errno))
  "fail_output's test: is a write failure with ERRNO to be reported?
   A broken pipe is not, except in the modes that say so."
  (or (/= errno sb-posix:epipe)
      (eq policy :exit)
      (eq policy :warn)))

;;; api.cl ends here
