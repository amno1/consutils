;;; kernels/z85-decode.cl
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

;;; AVX-512 VBMI/DQ Z85 decoder:
;;; Translates 40 Z85 characters (8 groups of 5) -> 32 octets, rejecting any
;;; character outside Z85 and any 5-digit group whose value exceeds 2^32 - 1.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+(and avx512vbmi avx512dq)
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (defun %z85-decode-half (half)
      (bytes->u8.64 (lambda (i)
                      (or (position (+ i (* 64 half)) +z85-alphabet-bytes+)
                          255))))

    (sb-ext:define-load-time-global +z85-decode-lo+
      (%z85-decode-half 0))
    (sb-ext:define-load-time-global +z85-decode-hi+
      (%z85-decode-half 1))

    ;; Gather 8 groups of 5 Z85 digits into bytes 0..4 of each 8-byte lane:
    ;; lane g holds [d0 d1 d2 d3 d4 0 0 0] (bytes 5..7 zeroed by weights below).
    (sb-ext:define-load-time-global +z85-dec-unpack+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g r) (floor i 8)
                        (if (< r 5) (+ (* 5 g) r) 0)))))

    ;; VPMADDUBSW signed weights per 8-byte lane:
    ;; (d0*85 + d1), (d2*85 + d3), (d4*1 + 0), 0.
    (sb-ext:define-load-time-global +z85-dec-mul-bytes+
      (avx512bw:s8.64!
       (bytes->u8.64 (lambda (i) (aref #(85 1 85 1 1 0 0 0) (mod i 8))))))

    ;; VPMADDWD weights per 8-byte lane:
    ;; [7225, 1, 1, 0] -> [d0*85^3+...+d3, d4].
    (sb-ext:define-load-time-global +z85-dec-mul-words+
      (avx512bw:s16.32!
       (bytes->u8.64
        (lambda (i)
          ;; Little-endian 16-bit ints: 7225 = #x1C39 -> (#x39, #x1C).
          (aref #(#x39 #x1C 1 0 1 0 0 0) (mod i 8))))))

    ;; Big-endian store order of the low 32 bits from each 64-bit lane.
    (sb-ext:define-load-time-global +z85-dec-pack+
      (bytes->u8.64 (lambda (i)
                      (if (< i 32)
                          (multiple-value-bind (g r) (floor i 4)
                            (+ (* 8 g) (- 3 r)))
                          0)))))

  (declaim (inline %decode-z85-vector %z85-lone-newline-p
                   %decode-z85-partial decode-z85-avx512-sap))

  (defun %decode-z85-vector (digits unpack mul-bytes mul-words pack k85 mask32)
    "Decode 8 Z85 groups in DIGITS (bytes 0..39).
Returns (values packed-32-bytes overflow-mask), where bit g of overflow-mask
is 1 iff group g evaluates >= 2^32."
    (declare (type avx512bw:u8.64 digits unpack pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (type avx512f:u64.8 k85 mask32)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let* ((g (avx512vbmi:u8.64-permute unpack digits))
           (w16 (avx512bw:s16.32-maddubs g mul-bytes))
           (w32 (avx512bw:u64.8! (avx512bw:s16.32-madd w16 mul-words)))
           (hi (avx512f:u64.8-and w32 mask32))
           (d4 (avx512f:u64.8-shiftr w32 32))
           (val (avx512f:u64.8+ (avx512dq:u64.8-mullo hi k85) d4))
           (ovf (avx512f:m64.8-value (avx512f:u64.8-mask> val mask32))))
      (values (avx512vbmi:u8.64-permute pack (avx512bw:u8.64! val))
              ovf)))

  (defun %z85-lone-newline-p (in i bad k)
    (declare (type sb-sys:system-area-pointer in)
             (type (and fixnum unsigned-byte) i)
             (type (unsigned-byte 64) bad)
             (type (integer 0 63) k)
             (optimize (speed 3) (safety 1)))
    (and (<= k 40)
         (= (sb-sys:sap-ref-8 in (+ i k)) 10)
         (zerop (logand bad (1- bad) #x01ffffffffff))))

  (defun %decode-z85-partial (in i out o k digits unpack mul-bytes mul-words
                              pack k85 mask32)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i o)
             (type (integer 0 39) k)
             (type avx512bw:u8.64 digits unpack pack)
             (type avx512bw:s8.64 mul-bytes)
             (type avx512bw:s16.32 mul-words)
             (type avx512f:u64.8 k85 mask32)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (multiple-value-bind (groups rem) (floor k 5)
      (declare (type (integer 0 7) groups)
               (type (integer 0 4) rem))
      (let ((q (- k rem))
            (bytes (* 4 groups))
            (newline (= (sb-sys:sap-ref-8 in (+ i k)) 10)))
        (declare (type (integer 0 35) q)
                 (type (integer 0 28) bytes))
        (when (plusp groups)
          (multiple-value-bind (decoded ovf)
              (%decode-z85-vector digits unpack mul-bytes mul-words
                                  pack k85 mask32)
            (declare (type (unsigned-byte 8) ovf))
            ;; Overflow in any prefix group: let scalar handler diagnose it.
            (unless (zerop (logand ovf (1- (ash 1 groups))))
              (return-from %decode-z85-partial (values i o nil)))
            (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask bytes) out o)
                  decoded)
            (incf i q)
            (incf o bytes)))
        (cond
          ((and newline (= q k)) (values (1+ i) o t))
          (t (values i o (and newline (plusp q))))))))

  (defun decode-z85-avx512-sap (in i n out o)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i n o)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((lo +z85-decode-lo+)
          (hi +z85-decode-hi+)
          (unpack +z85-dec-unpack+)
          (mul-bytes +z85-dec-mul-bytes+)
          (mul-words +z85-dec-mul-words+)
          (pack +z85-dec-pack+)
          (drop +drop-byte-table+)
          (k85 (avx512f:u64.8 85))
          (mask32 (avx512f:u64.8 #xFFFFFFFF))
          (mask32bytes (low-bits-mask 32)))
      (declare (type avx512bw:u8.64 lo hi unpack pack)
               (type avx512bw:s8.64 mul-bytes)
               (type avx512bw:s16.32 mul-words)
               (type avx512f:u64.8 k85 mask32)
               (type (simple-array (unsigned-byte 8) (4096)) drop))
      (loop while (<= (+ i 64) n)
            do (let* ((v (avx512bw:u8.64-sap-ref in i))
                      (digits (avx512vbmi:u8.64-permi2 v lo hi))
                      (bad (avx512bw:m8.64-value
                            (avx512bw:m8.64-from-u8.64
                             (avx512bw:u8.64-or v digits))))
                      (bad40 (logand bad #xFFFFFFFFFF)))
                 (declare (type (unsigned-byte 64) bad bad40))
                 (if (zerop bad40)
                     (multiple-value-bind (decoded ovf)
                         (%decode-z85-vector digits unpack mul-bytes mul-words
                                             pack k85 mask32)
                       (unless (zerop ovf)
                         (return))
                       (setf (avx512bw:u8.64-sap-ref-masked mask32bytes out o)
                             decoded)
                       (incf i 40)
                       (incf o 32))
                     (let ((k (sb-kernel:count-trailing-zeros bad40)))
                       (declare (type (integer 0 39) k))
                       (if (%z85-lone-newline-p in i bad k)
                           (let ((shifted (avx512vbmi:u8.64-permute
                                           (avx512bw:u8.64-aref drop (* 64 k))
                                           digits)))
                             (multiple-value-bind (decoded ovf)
                                 (%decode-z85-vector shifted unpack mul-bytes
                                                     mul-words pack k85 mask32)
                               (unless (zerop ovf)
                                 (return))
                               (setf (avx512bw:u8.64-sap-ref-masked mask32bytes
                                                                    out o)
                                     decoded)
                               (incf i 41)
                               (incf o 32)))
                           (multiple-value-bind (ni no more)
                               (%decode-z85-partial in i out o k digits unpack
                                                    mul-bytes mul-words pack
                                                    k85 mask32)
                             (setf i ni o no)
                             (unless more (return))))))))
      (values i o)))

  (declaim (notinline decode-z85-avx512-sap)))

;;; kernels/z85-decode.cl ends here
