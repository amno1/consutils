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

;;; Driver for seq.

;;; Code:

(in-package #:seq.driver)

(defun %parse-or-die (arg)
  (declare (type string arg))
  (multiple-value-bind (op err) (scan-arg arg)
    (cond
      ((eq err :invalid)
       (program-usage-failure "invalid floating point argument: ~a"
                              (quote-arg arg)))
      ((eq err :nan)
       (program-usage-failure "invalid ~a argument: ~a"
                              (quote-arg "not-a-number")
                              (quote-arg arg)))
      (t op))))

(defun %parse-fast-step (s)
  "If S is ASCII digits in 1..+SEQ-FAST-STEP-LIMIT+, return it; else NIL."
  (declare (type string s)
           (inline decimal-digit-char-p))
  (with-cstrings (s)
    (let ((len (length s)))
      (when (plusp len)
        (loop with n of-type fixnum = 0
              for i of-type fixnum from 0 below len
              for ch = (char s i)
              do (unless (decimal-digit-char-p ch :ascii)
                   (return nil))
                 (setf n (+ (* n 10) (- (char-code ch) #.(char-code #\0))))
                 (when (> n +seq-fast-step-limit+)
                   (return nil))
              finally (return (when (plusp n) n)))))))

(defun %digit-operands-p (ops)
  "If OPS are digits only with a fast-path step, return that step; else NIL."
  (declare (type list ops))
  (destructuring-bind (a &optional b c) ops
    (cond
      ((not (all-digits-p a)) nil)
      ((null b) 1)
      ((null c) (and (all-digits-p b) 1))
      (t (and (all-digits-p c) (%parse-fast-step b))))))

(defun %run-digit-fast (ops step separator)
  "Run the fast path on OPS with integer STEP and single-byte SEPARATOR."
  (declare (type list ops)
           (type fixnum step)
           (type character separator))
  (let ((n (length ops)))
    (seq-fast (if (= n 1) "1" (first ops))
              (car (last ops))
              step
              (char-code separator))))

(defun %parse-operands (ops)
  "Return the first, step and last operands that OPS stand for."
  (declare (type list ops))
  (let ((one (make-seq-operand :value 1 :width 1 :precision 0)))
    (destructuring-bind (a &optional b c) ops
      (let ((x (%parse-or-die a)))
        (if (null b)
            (values one one x)
            (let ((y (%parse-or-die b)))
              (cond
                ((null c) (values x one y))
                (t
                 (when (eql (seq-operand-value y) 0)
                   (program-usage-failure "invalid Zero increment value: ~a"
                                          (quote-arg b)))
                 (values x y (%parse-or-die c))))))))))

(declaim (inline %no-decimals-p))
(defun %no-decimals-p (operand)
  "Return true if OPERAND was written without decimals."
  (declare (type seq-operand operand))
  (eql (seq-operand-precision operand) 0))

(defun %integer-fast-p (first step last)
  "Return true if the fast path can count FIRST by STEP up to LAST."
  (declare (type seq-operand first step last))
  (let ((increment (seq-operand-value step))
        (limit (seq-operand-value last)))
    (and (%no-decimals-p first)
         (%no-decimals-p step)
         (%no-decimals-p last)
         (not (seq-operand-minus-zero-p first))
         (not (seq-operand-minus-zero-p last))
         (typep (seq-operand-value first) '(rational 0))
         (rationalp increment)
         (< 0 increment)
         (<= increment +seq-fast-step-limit+)
         (typep limit '(or (rational 0) (eql :pos-inf))))))

(defun %run-integer-fast (first step last separator)
  "Run the fast path on parsed operands that %INTEGER-FAST-P accepts."
  (declare (type seq-operand first step last)
           (type character separator))
  (flet ((digits (value)
           (write-to-string (truncate value) :base 10)))
    (seq-fast (digits (seq-operand-value first))
              (if (eq (seq-operand-value last) :pos-inf)
                  "inf"
                  (digits (seq-operand-value last)))
              (truncate (seq-operand-value step))
              (char-code separator))))

(defun run (config)
  "Validate operands in CONFIG, dispatch seq-fast or print-numbers, return 0."
  (let* ((ops (seq-config-operands config))
         (equal-width (seq-config-equal-width-p config))
         (format (seq-config-format-str config))
         (separator (seq-config-separator config))
         (raw-sep-p (seq-config-raw-separator-p config))
         (fast-p (and (not equal-width)
                      (null format)
                      (= (length separator) 1)
                      (< (char-code (char separator 0))
                         (if raw-sep-p 256 128))))
         (fast-step (and fast-p (%digit-operands-p ops))))
    ;; Fast non-negative integer check before scan-arg.
    (if fast-step
        (%run-digit-fast ops fast-step (char separator 0))
        (multiple-value-bind (first step last) (%parse-operands ops)
          ;; Secondary fast path for integers like 1e1 or 'inf' end.
          (if (and fast-p (%integer-fast-p first step last))
              (%run-integer-fast first step last (char separator 0))
              (print-numbers first step last format equal-width
                             (if raw-sep-p
                                 (string-bytes separator)
                                 separator)))))
    0))

;;; driver.cl ends here
