;;; kernels/base32-decode.cl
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

;;; AVX-512 VBMI Base32 / Base32hex decoding:
;;; 64 characters -> 40 decoded bytes in 7 instructions.
;;; Stops at padding, invalid characters, multiple newlines, or tail < 64 bytes
;;; so the portable decoder finishes with exact GNU partial-group semantics.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+avx512vbmi
(progn
  ;; GNU accepts W-Z in base32hex with their base32 values.
  (sb-ext:define-load-time-global +b32-decode-lo+
      (decode-table-half +base32-alphabet-bytes+ 0))
  (sb-ext:define-load-time-global +b32-decode-hi+
      (decode-table-half +base32-alphabet-bytes+ 1))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (defun %b32hex-decode-half (half)
      (bytes->u8.64 (lambda (i)
                      (let ((code (+ i (* 64 half))))
                        (or (position code +base32hex-alphabet-bytes+)
                            (position code +base32-alphabet-bytes+)
                            255)))))

    (sb-ext:define-load-time-global +b32hex-decode-lo+
      (%b32hex-decode-half 0))
    (sb-ext:define-load-time-global +b32hex-decode-hi+
      (%b32hex-decode-half 1))

    (sb-ext:define-load-time-global +b32-decode-mul-bytes+
      (avx512bw:s8.64!
       (bytes->u8.64 (lambda (i) (if (evenp i) 32 1)))))

    ;; [1024, 1] per 32-bit lane: 1024 = 0x0400 -> bytes (0, 4, 1, 0)
    (sb-ext:define-load-time-global +b32-decode-mul-words+
      (avx512bw:s16.32!
       (bytes->u8.64 (lambda (i) (aref #(0 4 1 0) (mod i 4))))))

    (sb-ext:define-load-time-global +b32-decode-pack+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g r) (floor i 5)
                        (if (< g 8) (+ (* 8 g) (- 4 r)) 0))))))

  (declaim (inline %decode-32-vector %decode-32-clean-pairs
                   %b32-lone-newline-p %decode-32-without
                   %decode-32-partial decode-base32-avx512-sap))

  (defun %decode-32-vector (digits mul-bytes mul-words pack)
    "Decode 64 five-bit DIGITS into 40 packed bytes in bytes 0..39."
    (declare (type avx512bw:u8.64 digits pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let* ((w16 (avx512bw:s16.32-maddubs digits mul-bytes))
           (w32 (avx512bw:u64.8! (avx512bw:s16.32-madd w16 mul-words)))
           (packed (avx512bw:u64.8-or (avx512bw:u64.8-shiftl w32 20)
                                      (avx512bw:u64.8-shiftr w32 32))))
      (avx512vbmi:u8.64-permute pack (avx512bw:u8.64! packed))))

  (defun %decode-32-clean-pairs (in i n out o lo hi mul-bytes mul-words pack)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i n o)
             (type avx512bw:u8.64 lo hi pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (loop with mask40 = (low-bits-mask 40)
          while (<= (+ i 128) n)
          do (let* ((v1 (avx512bw:u8.64-sap-ref in i))
                    (v2 (avx512bw:u8.64-sap-ref in (+ i 64)))
                    (d1 (avx512vbmi:u8.64-permi2 v1 lo hi))
                    (d2 (avx512vbmi:u8.64-permi2 v2 lo hi)))
               (unless (zerop (%decode-bad-bytes v1 d1 v2 d2))
                 (return))
               (setf (avx512bw:u8.64-sap-ref-masked mask40 out o)
                     (%decode-32-vector d1 mul-bytes mul-words pack)
                     (avx512bw:u8.64-sap-ref-masked mask40 out (+ o 40))
                     (%decode-32-vector d2 mul-bytes mul-words pack))
               (incf i 128)
               (incf o 80)))
    (values i o))

  (defun %b32-lone-newline-p (in i bad k)
    (declare (type sb-sys:system-area-pointer in)
             (type (and fixnum unsigned-byte) i)
             (type (unsigned-byte 64) bad)
             (type (integer 0 63) k)
             (optimize (speed 3) (safety 1)))
    (and (<= k 56)
         (= (sb-sys:sap-ref-8 in (+ i k)) 10)
         (zerop (logand bad (1- bad) #x01ffffffffffffff))))

  (defun %decode-32-without (k digits mul-bytes mul-words pack drop)
    (declare (type (integer 0 56) k)
             (type avx512bw:u8.64 digits pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (type (simple-array (unsigned-byte 8) (4096)) drop)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (%decode-32-vector
     (avx512vbmi:u8.64-permute (avx512bw:u8.64-aref drop (* 64 k)) digits)
     mul-bytes mul-words pack))

  (defun %decode-32-partial (in i out o k digits mul-bytes mul-words pack)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i o)
             (type (integer 0 63) k)
             (type avx512bw:u8.64 digits pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let* ((q (logandc2 k 7))
           (bytes (* 5 (ash q -3)))
           (newline (= (sb-sys:sap-ref-8 in (+ i k)) 10)))
      (declare (type (integer 0 56) q) (type (integer 0 35) bytes))
      (when (plusp q)
        (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask bytes) out o)
              (%decode-32-vector digits mul-bytes mul-words pack))
        (incf i q)
        (incf o bytes))
      (cond
        ((and newline (= q k)) (values (1+ i) o t))
        (t (values i o (and newline (plusp q)))))))

  (defun decode-base32-avx512-sap (in i n out o hex)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i n o)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((lo (if hex +b32hex-decode-lo+ +b32-decode-lo+))
          (hi (if hex +b32hex-decode-hi+ +b32-decode-hi+))
          (mul-bytes +b32-decode-mul-bytes+)
          (mul-words +b32-decode-mul-words+)
          (pack +b32-decode-pack+)
          (drop +drop-byte-table+)
          (mask40 (low-bits-mask 40))
          (mask35 (low-bits-mask 35))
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
                       (setf (avx512bw:u8.64-sap-ref-masked mask40 out o)
                             (%decode-32-vector digits mul-bytes mul-words
                                                pack))
                       (incf i 64)
                       (incf o 40)
                       (if (= clean 1)
                           (progn
                             (setf clean 0)
                             (multiple-value-setq (i o)
                               (%decode-32-clean-pairs in i n out o lo hi
                                                       mul-bytes mul-words
                                                       pack)))
                           (setf clean 1)))
                     (let ((k (sb-kernel:count-trailing-zeros bad)))
                       (declare (type (integer 0 63) k))
                       (setf clean 0)
                       (if (%b32-lone-newline-p in i bad k)
                           (progn
                             (setf (avx512bw:u8.64-sap-ref-masked mask35 out o)
                                   (%decode-32-without k digits mul-bytes
                                                       mul-words pack drop))
                             (incf i 57)
                             (incf o 35))
                           (multiple-value-bind (ni no continue-p)
                               (%decode-32-partial in i out o k digits
                                                   mul-bytes mul-words pack)
                             (setf i ni o no)
                             (unless continue-p (return))))))))
      (values i o)))

  (declaim (notinline decode-base32-avx512-sap)))

;;; kernels/base32-decode.cl ends here
