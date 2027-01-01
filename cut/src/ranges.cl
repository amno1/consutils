;;; ranges.cl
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

;;; The LIST of cut: byte, character or field positions, as sorted ranges.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(define-condition list-error (error)
  ((text :initarg :text :reader list-error-text))
  (:documentation "A LIST that is not valid.  TEXT is the message.")
  (:report (lambda (condition stream)
             (write-string (list-error-text condition) stream))))

(defconstant +open-end+ most-positive-fixnum
  "The end of a range like 3-, which goes to the end of the line.")

(defconstant +largest-position+ (- (expt 2 64) 2)
  "The largest position that is accepted. GNU cut keeps positions in 64 bits and
takes the largest of those to mean the end of the line.")

(defun list-failure (control &rest args)
  "Signal a LIST-ERROR whose text is made from CONTROL and ARGS."
  (error 'list-error :text (apply #'format nil control args)))

(defun %number-words (fields-p)
  "The words that the messages use for positions, for fields or for bytes and
characters. Returns four strings: for an invalid value, for 'numbered from 1',
for a value that is too large, and for a bad range."
  (if fields-p
      (values "invalid field value" "fields are numbered from 1"
              "field number" "invalid field range")
      (values "invalid byte/character position"
              "byte/character positions are numbered from 1"
              "byte/character offset" "invalid byte or character range")))

(defconstant +no-number+ (1- (expt 2 64))
  "Stands for a number that is not there.  A number that is read is never this
large, because that is an error.")

;; The accessors of the 64-bit slots box their results.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (item (:copier nil))
    "One item of a LIST while it is being read: the numbers on each side of the
dash, or +NO-NUMBER+ where there is none, and whether there is a dash."
    (lo +no-number+ :type (unsigned-byte 64))
    (hi +no-number+ :type (unsigned-byte 64))
    (dash nil :type boolean)))

(defun %read-number (text start fields-p)
  "Read the number in TEXT that starts at START. Returns its value as an
unsigned 64-bit integer and the index after its digits. A number that does not
fit in 64 bits (or equals 2^64 - 1) is an error."
  (declare (type cstring text)
           (type fixnum start))
  ;; A 64-bit value does not fit in a fixnum, so the result is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with limit of-type (unsigned-byte 64) = (floor +largest-position+ 10)
        with value of-type (unsigned-byte 64) = 0
        for pos of-type fixnum from start below (length text)
        for digit = (digit-char-p (char text pos))
        while digit
        do (when (or (> value limit)
                     (and (= value limit) (> digit 4)))
             (multiple-value-bind (invalid numbered large)
                 (%number-words fields-p)
               (declare (ignore invalid numbered))
               (list-failure "~a '~a' is too large" large
                             (subseq text start (or (position-if-not
                                                     #'digit-char-p text
                                                     :start start)
                                                    (length text))))))
           (setf value (ldb (byte 64 0) (+ (* value 10) digit)))
        finally (return (values value pos))))

(defun %end-of-item-p (text pos)
  "True if POS is where an item of TEXT ends: at the end, or at a comma or a
blank."
  (declare (type cstring text)
           (type fixnum pos))
  (or (>= pos (length text))
      (member (char text pos) '(#\, #\Space #\Tab))))

(defun %finish-item (item fields-p)
  "The range of ITEM as (LO . HI) once it is read completely, or an error if it
is not valid. Endpoints are compared in 64 bits before clamping to +OPEN-END+."
  (multiple-value-bind (invalid numbered) (%number-words fields-p)
    (declare (ignore invalid))
    (let ((lo (item-lo item))
          (hi (item-hi item)))
      (declare (type (unsigned-byte 64) lo hi))
      (cond
        ((and (item-dash item) (= lo +no-number+) (= hi +no-number+))
         (list-failure "invalid range with no endpoint: -"))
        ((or (= lo 0)
             (and (= lo +no-number+) (not (item-dash item))))
         (list-failure "~a" numbered))
        ((not (item-dash item))
         (let ((clamped (min lo +open-end+)))
           (cons clamped clamped)))
        ;; A range like -0 or 2-0 ends before it starts.
        ((and (/= hi +no-number+) (> (if (= lo +no-number+) 1 lo) hi))
         (list-failure "invalid decreasing range"))
        (t (cons (if (= lo +no-number+) 1 (min lo +open-end+))
                 (if (= hi +no-number+) +open-end+ (min hi +open-end+))))))))

(defun %read-item (text start fields-p)
  "Read the item of TEXT that starts at START. Returns its range as (LO . HI)
and the index where it ends."
  (declare (type cstring text)
           (type fixnum start))
  (multiple-value-bind (invalid numbered large range) (%number-words fields-p)
    (declare (ignore numbered large))
    (loop with item = (make-item)
          with pos of-type fixnum = start
          until (%end-of-item-p text pos)
          do (let ((c (char text pos)))
               (cond
                 ((char= c #\-)
                  (when (item-dash item)
                    (list-failure "~a" range))
                  (setf (item-dash item) t)
                  (incf pos))
                 ((digit-char-p c)
                  (multiple-value-bind (value end)
                      (%read-number text pos fields-p)
                    (declare (type (unsigned-byte 64) value)
                             (type fixnum end))
                    (if (item-dash item)
                        (setf (item-hi item) value)
                        (setf (item-lo item) value))
                    (setf pos end)))
                 (t (list-failure "~a '~a'" invalid (subseq text pos)))))
          finally (return (values (%finish-item item fields-p) pos)))))

(defun %merge-ranges (ranges &optional coalesce-touching)
  "Sort the (LO . HI) RANGES and join the ones that overlap. When
COALESCE-TOUCHING is true (e.g. byte/character mode with no output delimiter),
adjacent ranges such as 1-2 and 3-4 are also merged into 1-4."
  (declare (type list ranges))
  (loop with sorted = (sort ranges #'< :key #'car)
        with merged = '()
        for range of-type cons in sorted
        do (let ((prev-hi (and merged (the fixnum (cdr (first merged))))))
             (if (and merged
                      (if coalesce-touching
                          (or (= prev-hi +open-end+)
                              (<= (the fixnum (car range))
                                  (the fixnum (1+ prev-hi))))
                          (<= (the fixnum (car range)) prev-hi)))
                 (setf (cdr (first merged))
                       (max prev-hi (the fixnum (cdr range))))
                 (push (cons (car range) (cdr range)) merged)))
        finally (return (nreverse merged))))

(defun %ranges-vector (ranges)
  "Make a vector of LO, HI, LO, HI and so on from the (LO . HI) RANGES."
  (declare (type list ranges))
  (let ((vector (make-array (* 2 (the fixnum (length ranges)))
                            :element-type 'fixnum)))
    (loop for (lo . hi) of-type (fixnum . fixnum) in ranges
          for i of-type fixnum from 0 by 2
          do (setf (aref vector i) lo
                   (aref vector (1+ i)) hi))
    vector))

(defun parse-range-list (text fields-p &optional coalesce-touching)
  "Parse the LIST in TEXT, as given to -b, -c or -f. Returns the sorted ranges
as a vector of LO, HI, LO, HI and so on, counting from 1. FIELDS-P picks the
words that the error messages use. When COALESCE-TOUCHING is true, adjacent
ranges are merged. An invalid TEXT signals a LIST-ERROR."
  (declare (type cstring text))
  (loop with pos of-type fixnum = 0
        with ranges = '()
        do (multiple-value-bind (range end) (%read-item text pos fields-p)
             (push range ranges)
             (setf pos end))
        until (>= pos (length text))
        do (incf pos)
        finally (return (%ranges-vector (%merge-ranges ranges
                                                       coalesce-touching)))))

(defun complement-ranges (ranges)
  "The positions that the vector RANGES leaves out, as a vector of ranges in the
same form."
  (declare (type (simple-array fixnum (*)) ranges))
  (loop with next of-type fixnum = 1
        with open-p = nil
        with gaps = '()
        for i of-type fixnum from 0 below (length ranges) by 2
        for lo of-type fixnum = (aref ranges i)
        for hi of-type fixnum = (aref ranges (1+ i))
        do (when (and (not open-p) (< next lo))
             (push (cons next (1- lo)) gaps))
           (if (= hi +open-end+)
               (setf open-p t)
               (setf next (1+ hi)))
        finally (progn
                  (unless open-p
                    (push (cons next +open-end+) gaps))
                  (return (%ranges-vector (nreverse gaps))))))

;;; ranges.cl ends here
