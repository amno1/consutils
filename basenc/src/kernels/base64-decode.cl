;;; kernels/base64-decode.cl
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

;;; AVX-512 VBMI base64 decoding of the common case, after Muła and Lemire
;;; (Base64 encoding and decoding at almost the speed of a memory copy, 2020).
;;; 64 characters become 48 bytes in five instructions:
;;;
;;;  1. VPERMI2B looks every character up in a 128 entry table of 6-bit values,
;;;     0xFF for the characters that are not in the alphabet;
;;;  2. VPMADDUBSW and VPMADDWD put four 6-bit values together into 24 bits;
;;;  3. VPERMB takes the three bytes of each 24 bit group into place.
;;;
;;; A byte is bad if bit 7 is set in it or in its table entry, which covers the
;;; characters of 128 and over that the table lookup sees as ASCII.
;;;
;;; A block with one newline among its first 61 bytes, as wrapped text has, is
;;; closed up with one more VPERMB of the digits: 60 digits, 15 whole groups,
;;; remain, wherever in a group the newline was.
;;;
;;; The kernel consumes only whole groups of four digits and the newlines among
;;; and after them. It stops at anything else, a bad character, `=', the end of
;;; the input, and leaves it to the portable decoder, which is the one that
;;; knows what GNU does with it.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+avx512vbmi
(defun decode-table-half (alphabet half)
  "The 6-bit values of the 64 ASCII characters from 64 * HALF, 255
for others."
  (declare (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (bytes->u8.64 (lambda (i)
                  (or (position (+ i (* 64 half)) alphabet) 255))))

#+avx512vbmi
(sb-ext:define-load-time-global +b64-decode-lo+
    (decode-table-half +base64-alphabet-bytes+ 0))

#+avx512vbmi
(sb-ext:define-load-time-global +b64-decode-hi+
    (decode-table-half +base64-alphabet-bytes+ 1))

#+avx512vbmi
(sb-ext:define-load-time-global +b64url-decode-lo+
    (decode-table-half +base64url-alphabet-bytes+ 0))

#+avx512vbmi
(sb-ext:define-load-time-global +b64url-decode-hi+
    (decode-table-half +base64url-alphabet-bytes+ 1))

#+avx512vbmi
;; Multipliers 64, 1 for the bytes, 4096, 1 for the 16-bit words.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:define-load-time-global +b64-decode-mul-bytes+
    (avx512bw:s8.64! (bytes->u8.64 (lambda (i) (if (evenp i) 64 1))))))

#+avx512vbmi
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:define-load-time-global +b64-decode-mul-words+
    (avx512bw:s16.32!
     (bytes->u8.64 (lambda (i) (aref #(0 16 1 0) (mod i 4)))))))

#+avx512vbmi
;; Byte K of the result is byte (4 * (K div 3) + 2 - K mod 3) of the groups.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:define-load-time-global +b64-decode-pack+
    (bytes->u8.64 (lambda (i)
                    (multiple-value-bind (g r) (floor i 3)
                      (if (< g 16) (+ (* 4 g) (- 2 r)) 0))))))

#+avx512vbmi
;; Row K: i -> i for i < K, i -> i + 1 from K on, which drops byte K.
(sb-ext:define-load-time-global +drop-byte-table+
    (let ((table (make-array (* 64 64) :element-type '(unsigned-byte 8))))
      (dotimes (k 64 table)
        (dotimes (i 64)
          (setf (aref table (+ (* k 64) i))
                (if (< i k) i (mod (1+ i) 64)))))))

#+avx512vbmi
(declaim (inline %decode-vector %decode-bad-bytes %decode-clean-pairs
                 %lone-newline-p %decode-without %decode-partial))

#+avx512vbmi
(defun %decode-vector (digits mul-bytes mul-words pack)
  "The 48 bytes that the 64 six-bit DIGITS stand for."
  (declare (type avx512bw:u8.64 digits pack)
           (type avx512bw:s8.64 mul-bytes)
           (type avx512bw:s16.32 mul-words)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (avx512vbmi:u8.64-permute
   pack
   (avx512bw:u8.64!
    (avx512bw:s16.32-madd (avx512bw:s16.32-maddubs digits mul-bytes)
                          mul-words))))

#+avx512vbmi
(defun %decode-bad-bytes (v1 d1 v2 d2)
  "A bit for each place where one of two blocks, with digits D1 and D2, holds
something that is not a digit."
  (declare (type avx512bw:u8.64 v1 d1 v2 d2)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (avx512bw:m8.64-value
   (avx512bw:m8.64-from-u8.64
    (avx512bw:u8.64-or (avx512bw:u8.64-or v1 d1) (avx512bw:u8.64-or v2 d2)))))

#+avx512vbmi
(defun %decode-clean-pairs (in i n out o lo hi mul-bytes mul-words pack)
  "Decode two blocks at a time while both hold only digits, as unwrapped text
does.  Returns the new I and O."
  (declare (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) i n o)
           (type avx512bw:u8.64 lo hi pack)
           (type avx512bw:s8.64 mul-bytes)
           (type avx512bw:s16.32 mul-words)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with mask48 = (low-bits-mask 48)
        while (<= (+ i 128) n)
        do (let* ((v1 (avx512bw:u8.64-sap-ref in i))
                  (v2 (avx512bw:u8.64-sap-ref in (+ i 64)))
                  (d1 (avx512vbmi:u8.64-permi2 v1 lo hi))
                  (d2 (avx512vbmi:u8.64-permi2 v2 lo hi)))
             (unless (zerop (%decode-bad-bytes v1 d1 v2 d2))
               (return))
             (setf (avx512bw:u8.64-sap-ref-masked mask48 out o)
                   (%decode-vector d1 mul-bytes mul-words pack)
                   (avx512bw:u8.64-sap-ref-masked mask48 out (+ o 48))
                   (%decode-vector d2 mul-bytes mul-words pack))
             (incf i 128)
             (incf o 96)))
  (values i o))

#+avx512vbmi
(defun %lone-newline-p (in i bad k)
  "True if byte K of the block at I of IN, the first one set in BAD, is a
newline and the only one of the first 61 that is not a digit."
  (declare (type sb-sys:system-area-pointer in)
           (type (and fixnum unsigned-byte) i)
           (type (unsigned-byte 64) bad)
           (type (integer 0 63) k)
           (optimize (speed 3) (safety 1)))
  (and (<= k 60)
       (= (sb-sys:sap-ref-8 in (+ i k)) 10)
       (zerop (logand bad (1- bad) #x1fffffffffffffff))))

#+avx512vbmi
(defun %decode-without (k digits mul-bytes mul-words pack drop)
  "The 45 bytes of the 60 first DIGITS left once the one at K is taken out."
  (declare (type (integer 0 60) k)
           (type avx512bw:u8.64 digits pack)
           (type avx512bw:s8.64 mul-bytes)
           (type avx512bw:s16.32 mul-words)
           (type (simple-array (unsigned-byte 8) (4096)) drop)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%decode-vector (avx512vbmi:u8.64-permute
                   (avx512bw:u8.64-aref drop (* 64 k)) digits)
                  mul-bytes mul-words pack))

#+avx512vbmi
(defun %decode-partial (in i out o k digits mul-bytes mul-words pack)
  "Decode the whole groups before byte K, the first one that is not a digit, of
the block at I of IN.  Returns the new I and O, and true if decoding can go on
from there."
  (declare (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) i o)
           (type (integer 0 63) k)
           (type avx512bw:u8.64 digits pack)
           (type avx512bw:s8.64 mul-bytes)
           (type avx512bw:s16.32 mul-words)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((q (logandc2 k 3))
         (bytes (* 3 (ash q -2)))
         (newline (= (sb-sys:sap-ref-8 in (+ i k)) 10)))
    (declare (type (integer 0 60) q) (type (integer 0 45) bytes))
    (when (plusp q)
      (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask bytes) out o)
            (%decode-vector digits mul-bytes mul-words pack))
      (incf i q)
      (incf o bytes))
    (cond
      ;; A newline right after a group: skip it.
      ((and newline (= q k)) (values (1+ i) o t))
      ;; One further on is dealt with by a load that starts nearer to it.
      (t (values i o (and newline (plusp q)))))))

#+avx512vbmi
(declaim (inline decode-base64-avx512-sap))

#+avx512vbmi
(defmacro %b64-after-clean-block (clean i o pairs)
  "Call PAIRS after the second clean block in a row and set I and O to its
values.  CLEAN is 1 if the last block was clean."
  ;; This tests the other way round from %AFTER-CLEAN-BLOCK, which keeps the
  ;; compiled code as it was.  We count again after PAIRS, or one clean block
  ;; would send us straight back to where PAIRS gave up.
  `(if (= ,clean 0)
       (setf ,clean 1)
       (progn
         (setf ,clean 0)
         (multiple-value-setq (,i ,o) ,pairs))))

#+avx512vbmi
(defun decode-base64-avx512-sap (in i n out o url)
  "Decode what it can of the N bytes at IN from I on to OUT from O on.
Returns the new I and O, where the portable decoder takes over."
  (declare (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) i n o)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((lo (if url +b64url-decode-lo+ +b64-decode-lo+))
        (hi (if url +b64url-decode-hi+ +b64-decode-hi+))
        (mul-bytes +b64-decode-mul-bytes+)
        (mul-words +b64-decode-mul-words+)
        (pack +b64-decode-pack+)
        (drop +drop-byte-table+)
        (mask48 (low-bits-mask 48))
        (mask45 (low-bits-mask 45))
        ;; Blocks of nothing but digits seen in a row.
        (clean 0))
    (declare (type avx512bw:u8.64 lo hi pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (type (simple-array (unsigned-byte 8) (4096)) drop)
             (type (integer 0 1) clean))
    (loop while (<= (+ i 64) n)
          do (let* ((v (avx512bw:u8.64-sap-ref in i))
                    (digits (avx512vbmi:u8.64-permi2 v lo hi))
                    (bad (avx512bw:m8.64-value
                          (avx512bw:m8.64-from-u8.64
                           (avx512bw:u8.64-or v digits)))))
               (declare (type (unsigned-byte 64) bad))
               (if (zerop bad)
                   (progn
                     (%take-block mask48 out o
                                  (%decode-vector digits mul-bytes mul-words
                                                  pack)
                                  i 64 48)
                     ;; The text is unwrapped, so it is worth taking two
                     ;; blocks at a time.
                     (%b64-after-clean-block
                      clean i o
                      (%decode-clean-pairs in i n out o lo hi mul-bytes
                                           mul-words pack)))
                   (let ((k (sb-kernel:count-trailing-zeros bad)))
                     (declare (type (integer 0 63) k))
                     (setf clean 0)
                     (if (%lone-newline-p in i bad k)
                         (%take-block mask45 out o
                                      (%decode-without k digits mul-bytes
                                                       mul-words pack drop)
                                      i 61 45)
                         (%take-partial
                          i o (%decode-partial in i out o k digits mul-bytes
                                               mul-words pack)))))))
    (values i o)))

;;; kernels/base64-decode.cl ends here
