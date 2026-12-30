;;; repl.cl -- factor as Lisp functions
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

(in-package #:factor.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %expand-factors (factor-alist)
  (loop for (p . e) in factor-alist
        nconc (make-list e :initial-element p)))

(defun %words (line)
  "Return the parts of LINE that blanks separate."
  (declare (type string line))
  ;; The positions are of a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((blankp (c) (member c '(#\Space #\Tab #\Return))))
    (loop for start = (position-if-not #'blankp line)
            then (and end (position-if-not #'blankp line :start end))
          for end = (and start (position-if #'blankp line :start start))
          while start
          collect (subseq line start end))))

(defun factor:factor (numbers &key exponents debug (stream *standard-output*))
  "Factorize integer(s) NUMBERS into prime factors.
If NUMBERS is a single integer or string, returns the flat list of prime
factors (or an alist ((prime . exponent) ...) when EXPONENTS is true). If
NUMBERS is a list, returns a list of factorizations. If NUMBERS is NIL, reads
numbers separated by blanks or newlines from *STANDARD-INPUT*. Writes
formatted lines to STREAM when non-nil."
  (declare (ignore debug))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((factor.api:*exit-on-error* nil)
        (factor.api:*out-stream* stream)
        (factor.api:*stdout-tty* nil)
        (single-p (and numbers (not (listp numbers)))))
    (flet ((factor-one (x)
             (let* ((n (if (integerp x)
                           (if (< x 0)
                               (error
                                "factor: ~d is not a valid positive integer" x)
                               x)
                           (or (factor.api:parse-positive-integer
                                (princ-to-string x))
                               (error "factor: ~s is not a valid positive ~
                                       integer" x))))
                    (fs (factor.api:factorize n)))
               (when stream
                 (factor.api:lbuf-write-line
                  (factor.api:format-factors-line n fs exponents))
                 (factor.api:lbuf-flush))
               (if exponents fs (%expand-factors fs)))))
      (cond
        (single-p (factor-one numbers))
        (numbers (mapcar #'factor-one numbers))
        (t
         (loop for line = (read-line *standard-input* nil nil)
               while line
               nconc (mapcar #'factor-one (%words line))))))))

(defun factor:factor-string (numbers &rest options)
  "Return what FACTOR writes for NUMBERS, as a string.

OPTIONS are the keyword arguments of FACTOR other than STREAM."
  (with-output-to-string (out)
    (apply #'factor:factor numbers :stream out options)))

;;; repl.cl ends here
