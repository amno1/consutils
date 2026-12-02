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

;;; Niceness parsing, get/adjust operations via nice(2), and execvp wrapper.

;;; Code:

(in-package :nice.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (ftype (function (string)
                          (values (or null (integer -39 39)) &optional))
                parse-adjustment))

(defun parse-adjustment (str)
  "STR as a niceness adjustment clamped to the range of one, or NIL if it is
not a base 10 integer."
  (with-cstrings (str)
    (let* ((len (length str))
           (start (or (position-if-not
                       (lambda (c) (whitespace-char-p c :ascii))
                       str)
                      len))
           (signed (and (< start len) (find (char str start) "+-")))
           (digits (if signed (1+ start) start)))
      (when (and (< digits len)
                 (loop for j from digits below len
                       always (decimal-digit-char-p (char str j) :ascii)))
        (let* ((first (or (position #\0 str :start digits :test-not #'char=)
                          len))
               ;; Past two digits the number need not be read to be clamped.
               (magnitude
                 (cond ((= first len) 0)
                       ((> (- len first) 2) +max-adjustment+)
                       (t (min +max-adjustment+
                               (the (integer 0 99)
                                    (parse-integer str :start first)))))))
          (if (eql signed #\-) (- magnitude) magnitude))))))

(declaim (ftype (function () (values (or null (signed-byte 32))
                                     (or null errno) &optional))
                get-niceness)
         (ftype (function (integer) (values (or null errno) boolean &optional))
                adjust-niceness))

(defun get-niceness ()
  "Return (values niceness nil) on success, or (values nil errno) on error."
  (clear-errno)
  (let ((n (%getpriority +prio-process+ 0))
        (err (errno)))
    (if (and (= n -1) (not (zerop err)))
        (values nil err)
        (values n nil))))

(defun adjust-niceness (inc)
  "Adjust process niceness by INC, clamped to the range of an adjustment.

Returns NIL or an errno, and true if it was reading the niceness that failed."
  ;; The adjustment is an integer of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (cur err) (get-niceness)
    (if err
        (values err t)
        (let ((change (max +min-adjustment+ (min inc +max-adjustment+))))
          (clear-errno)
          (values (if (= (%setpriority +prio-process+ 0 (+ cur change)) -1)
                      (errno)
                      nil)
                  nil)))))

;;; api.cl ends here
