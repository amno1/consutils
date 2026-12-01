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

(in-package :seq)

(declaim (optimize (speed 3) (safety 1)))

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
(defun %digit-operands-p (ops)
  "Return true if OPS are digits only, with a step the fast path can take."
  ;; The step is an integer of any size.
  (declare (type list ops)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (destructuring-bind (a &optional b c) ops
    (and (all-digits-p a)
         (or (null b) (all-digits-p b))
         (or (null c)
             (and (let ((step (parse-integer b)))
                    (and (plusp step) (<= step +seq-fast-step-limit+)))
                  (all-digits-p c))))))

(defun %run-digit-fast (ops separator)
  "Run the fast path on OPS, which %DIGIT-OPERANDS-P accepts."
  ;; The step is an integer of any size.
  (declare (type list ops)
           (type character separator)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length ops)))
    (seq-fast (if (= n 1) "1" (first ops))
              (car (last ops))
              (if (= n 3) (parse-integer (second ops)) 1)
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

(defun %integral-p (operand)
  "Return true if OPERAND was written without a fraction."
  (declare (type seq-operand operand))
  ;; The precision is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (eql (seq-operand-precision operand) 0))

(defun %natural-p (value)
  "Return true if VALUE is a number that is not negative."
  ;; Operands are exact rationals of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (rationalp value) (>= value 0)))

(defun %integer-fast-p (first step last)
  "Return true if the fast path can count FIRST by STEP up to LAST."
  (declare (type seq-operand first)
           (type seq-operand step)
           (type seq-operand last))
  ;; Operands are exact rationals of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((increment (seq-operand-value step))
        (limit (seq-operand-value last)))
    (and (%integral-p first)
         (%integral-p step)
         (%integral-p last)
         (not (seq-operand-minus-zero-p first))
         (not (seq-operand-minus-zero-p last))
         (%natural-p (seq-operand-value first))
         (rationalp increment)
         (< 0 increment)
         (<= increment +seq-fast-step-limit+)
         (or (eq limit :pos-inf) (%natural-p limit)))))

(defun %run-integer-fast (first step last separator)
  "Run the fast path on parsed operands that %INTEGER-FAST-P accepts."
  (declare (type seq-operand first)
           (type seq-operand step)
           (type seq-operand last)
           (type character separator))
  ;; Operands are exact rationals of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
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
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((ops (mapcar #'cstr (seq-config-operands config)))
         (equal-width (seq-config-equal-width-p config))
         (format (seq-config-format-str config))
         (separator (cstr (seq-config-separator config)))
         (fast-p (and (not equal-width)
                      (null format)
                      (= (length separator) 1)
                      (< (char-code (char separator 0)) 256))))
    ;; Fast non-negative integer check before scan-arg
    (if (and fast-p (%digit-operands-p ops))
        (%run-digit-fast ops (char separator 0))
        (multiple-value-bind (first step last) (%parse-operands ops)
          ;; Secondary fast path for integers like 1e1 or 'inf' end
          (if (and fast-p (%integer-fast-p first step last))
              (%run-integer-fast first step last (char separator 0))
              (print-numbers first step last format equal-width separator))))
    0))

;;; driver.cl ends here
