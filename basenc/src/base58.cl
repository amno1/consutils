;;; base58.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; What both directions of base58 share. Base58 is one large number, which
;;; libgmp converts by itself: its base 58 uses other characters, so they are
;;; only translated. SB-GMP is what loads the library.
;;;
;;; Without libgmp at run time the number is converted in Lisp instead, split
;;; in two at a power of 58, over and over (api.cl and decode.cl).

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

;;; For the conversion in Lisp

(defconstant +leaf-digits+ 160
  "Digits up to which a base58 number is converted ten at a time.")

(defun %split-powers (ndigits)
  "58 to the +LEAF-DIGITS+ times 1, 2, 4 and so on, as far as those counts
are below NDIGITS."
  (declare (type (and fixnum unsigned-byte) ndigits)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((powers '()))
    ;; Square only when the result is used: the last one is the dearest.
    (loop for width of-type fixnum = +leaf-digits+ then (* 2 width)
          while (< width ndigits)
          do (push (if powers
                       (* (first powers) (first powers))
                       (expt 58 +leaf-digits+))
                   powers))
    (coerce (nreverse powers) 'simple-vector)))

;;; libgmp

(defun %gmp-p ()
  "True if libgmp is there to be used."
  (and sb-gmp:*gmp-version* (not sb-gmp:*gmp-disabled*)))

(sb-alien:define-alien-type nil
    (sb-alien:struct %mpz
      (alloc sb-alien:int)
      (size sb-alien:int)
      (limbs (* t))))

;; The addresses and sizes the routines return are boxed.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("__gmpz_init" %mpz-init) sb-alien:void
    (x (* (sb-alien:struct %mpz))))

  (sb-alien:define-alien-routine ("__gmpz_clear" %mpz-clear) sb-alien:void
    (x (* (sb-alien:struct %mpz))))

  (sb-alien:define-alien-routine ("__gmpz_import" %mpz-import) sb-alien:void
    (x (* (sb-alien:struct %mpz)))
    (count sb-alien:unsigned-long)
    (order sb-alien:int)
    (size sb-alien:unsigned-long)
    (endian sb-alien:int)
    (nails sb-alien:unsigned-long)
    (bytes sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("__gmpz_export" %mpz-export)
      sb-sys:system-area-pointer
    (bytes sb-sys:system-area-pointer)
    (count sb-sys:system-area-pointer)
    (order sb-alien:int)
    (size sb-alien:unsigned-long)
    (endian sb-alien:int)
    (nails sb-alien:unsigned-long)
    (x (* (sb-alien:struct %mpz))))

  (sb-alien:define-alien-routine ("__gmpz_sizeinbase" %mpz-size)
      sb-alien:unsigned-long
    (x (* (sb-alien:struct %mpz)))
    (base sb-alien:int))

  (sb-alien:define-alien-routine ("__gmpz_get_str" %mpz-get-str)
      sb-sys:system-area-pointer
    (text sb-sys:system-area-pointer)
    (base sb-alien:int)
    (x (* (sb-alien:struct %mpz))))

  (sb-alien:define-alien-routine ("__gmpz_set_str" %mpz-set-str) sb-alien:int
    (x (* (sb-alien:struct %mpz)))
    (text sb-sys:system-area-pointer)
    (base sb-alien:int)))

(defmacro with-mpz ((var) &body body)
  "Run BODY with VAR pointing to a GMP integer, released afterwards."
  (let ((z (gensym "Z")))
    `(sb-alien:with-alien ((,z (sb-alien:struct %mpz)))
       (let ((,var (sb-alien:addr ,z)))
         (%mpz-init ,var)
         (unwind-protect (progn ,@body)
           (%mpz-clear ,var))))))

;;; GMP writes the digits 0 to 57 of base 58 as 0-9, A-Z and a-v.

(declaim (type (simple-array (unsigned-byte 8) (58)) +gmp-digits+)
         (type (simple-array (unsigned-byte 8) (256)) +from-gmp-digits+))

(sb-ext:define-load-time-global +gmp-digits+
    (string-bytes
     "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuv"))

;; Run once, while loading.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:define-load-time-global +from-gmp-digits+
      (let ((table (make-array 256 :element-type '(unsigned-byte 8)
                                   :initial-element 0)))
        (dotimes (value 58 table)
          (setf (aref table (aref +gmp-digits+ value))
                (aref +base58-alphabet-bytes+ value))))))

(declaim (inline %mpz-digits))
(defun %mpz-digits (x base)
  "mpz_sizeinbase of X: the digits of it in BASE, exact for a power of 2 and
otherwise exact or one too many."
  ;; The routine answers with a boxed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (the (integer 1 #.most-positive-fixnum) (%mpz-size x base)))

(defun %gmp-text (input zeros)
  "The bytes of INPUT from ZEROS on, which are not all zero, as one number in
GMP's base 58.  Returns a new buffer with the digits from ZEROS on, and where
they end.  What is before them and after them is left to the caller."
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (and fixnum unsigned-byte) zeros))
  ;; Raw pointers go to libgmp.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-mpz (z)
    (sb-sys:with-pinned-objects (input)
      (%mpz-import z (- (length input) zeros) 1 1 0 0
                   (sb-sys:sap+ (sb-sys:vector-sap input) zeros)))
    (let* ((most (%mpz-digits z 58))
           ;; One more for the zero byte at the end.
           (text (make-array (+ zeros most 1)
                             :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (text)
        (%mpz-get-str (sb-sys:sap+ (sb-sys:vector-sap text) zeros) 58 z))
      ;; MOST is right or one too many.
      (values text (if (zerop (aref text (+ zeros most -1)))
                       (+ zeros most -1)
                       (+ zeros most))))))

(defun %gmp-encode (input zeros)
  "INPUT, which starts with ZEROS zero bytes and holds more than those, as
base58."
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (and fixnum unsigned-byte) zeros))
  ;; The count of zero bytes is a boxed word to FILL.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; GMP's number is gone by the time the digits are translated.
  (multiple-value-bind (text end) (%gmp-text input zeros)
    (declare (type (simple-array (unsigned-byte 8) (*)) text)
             (type (integer 0 #.array-dimension-limit) end))
    (fill text (char-code #\1) :end zeros)
    (loop for i of-type fixnum from zeros below end
          do (setf (aref text i) (aref +from-gmp-digits+ (aref text i))))
    (sb-kernel:%shrink-vector text end)))

(defun %gmp-decode (digits ones end)
  "The bytes that the base58 DIGITS below END stand for.  The first ONES of
them are 0, and more follow."
  (declare (type (simple-array (unsigned-byte 8) (*)) digits)
           (type (and fixnum unsigned-byte) ones end))
  ;; Raw pointers go to libgmp.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((text (make-array (1+ (- end ones)) :element-type '(unsigned-byte 8)
                                            :initial-element 0)))
    (loop for i of-type fixnum from ones below end
          do (setf (aref text (- i ones)) (aref +gmp-digits+ (aref digits i))))
    (with-mpz (z)
      (sb-sys:with-pinned-objects (text)
        (unless (zerop (%mpz-set-str z (sb-sys:vector-sap text) 58))
          (error 'invalid-input)))
      (let* ((size (ceiling (%mpz-digits z 2) 8))
             (bytes (make-array (+ ones size) :element-type '(unsigned-byte 8)
                                              :initial-element 0)))
        (sb-sys:with-pinned-objects (bytes)
          (%mpz-export (sb-sys:sap+ (sb-sys:vector-sap bytes) ones)
                       (sb-sys:int-sap 0) 1 1 0 0 z))
        bytes))))

;;; base58.cl ends here
