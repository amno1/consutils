;;; api.cl -- line numbering for nl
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

;;; A NUMBERER holds the settings and the current state of nl.  Call
;;; START-NUMBERING first, then NUMBER-FD once for each input, and
;;; STOP-NUMBERING at the end.  nl treats all inputs as one document, so the
;;; current section, line number and count of empty lines continue from one
;;; file to the next.

;;; Code:

(in-package #:nl.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +output-size+ (* 64 1024))
;; The number of bytes that are searched for newlines in one call.
(defconstant +batch+ 4096)
;; The size of the vectors that a line number and its blanks are copied from.
(defconstant +margin-size+ 64)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;; The constructor and accessors box the raw words.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (numberer (:copier nil))
    "Settings and current state of one run of nl."
    ;; A style is :ALL, :NONEMPTY, :NONE or a compiled regexp.
    (header :none)
    (body :nonempty)
    (footer :none)
    (start 1 :type (signed-byte 64))
    (increment 1 :type (signed-byte 64))
    (join 1 :type fixnum)
    (renumber t :type boolean)
    (format :rn :type (member :ln :rn :rz))
    (width 6 :type (integer 1 #x7fffffff))
    (separator (make-array 1 :element-type '(unsigned-byte 8)
                             :initial-element 9)
     :type octets)
    ;; An empty delimiter means that there are no sections.
    (delimiter (coerce #(92 58) 'octets) :type octets)
    ;; The slots below change while nl runs.
    (style :none)
    (registers nil)
    (number 1 :type (signed-byte 64))
    (overflow nil :type boolean)
    (blanks 0 :type fixnum)
    (digits (make-array 20 :element-type '(unsigned-byte 8)) :type octets)
    (out 1 :type fixnum)
    (buffer (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (fill 0 :type (integer 0 #.+output-size+))
    ;; Where the newlines of one batch of the input are.
    (newlines (make-array +batch+ :element-type '(unsigned-byte 32))
     :type (simple-array (unsigned-byte 32) (*)))
    ;; The current number and the separator, as they are written.  They are
    ;; kept from line to line, and the increment is added to the digits.  A
    ;; length of 0 means that they have to be written again.
    (margin (make-array +margin-size+ :element-type '(unsigned-byte 8))
     :type octets)
    (margin-length 0 :type (integer 0 #.+margin-size+))
    ;; Where the last digit of the number is in MARGIN.
    (last-digit 0 :type fixnum)
    ;; Spaces, for the lines without a number.
    (gap (make-array +margin-size+ :element-type '(unsigned-byte 8)
                                   :initial-element 32)
     :type octets)))


;;; Settings

(defun compile-style (pattern utf8)
  "Compile PATTERN and return a style that numbers the lines matching it.

PATTERN  holds the bytes of a basic regular expression.
UTF8     is true if the pattern and the input are UTF-8."
  (declare (type octets pattern))
  (compile-regexp pattern :utf8 utf8))

(defun %one-character-p (octets utf8)
  "Return true if OCTETS hold exactly one character.

UTF8 is true if OCTETS are UTF-8."
  (declare (type octets octets))
  ;; The decoded string is of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (= (length octets) 1)
      (and utf8
           (handler-case
               (= (length (sb-ext:octets-to-string
                           octets :external-format :utf-8))
                  1)
             (sb-int:character-decoding-error () nil)))))

(defun section-delimiter (octets utf8)
  "Return the section delimiter to use for OCTETS.

OCTETS  is the argument of -d.  A single character gets a colon after it.
UTF8    is true if OCTETS are UTF-8."
  (declare (type octets octets))
  (if (%one-character-p octets utf8)
      (concatenate 'octets octets #(58))
      octets))
