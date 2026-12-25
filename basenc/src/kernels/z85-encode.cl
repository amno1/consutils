;;; kernels/z85-encode.cl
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

;;; Z85 encoders on raw memory:
;;;   (ENCODE-Z85-xxx-SAP SRC N DST)
;;; encodes N bytes (a multiple of 4) at SRC into 5*(N/4) bytes at DST.
;;; The AVX-512 path requires AVX-512 VBMI + AVX-512 DQ (vpmullq) and divides
;;; 8 big-endian 32-bit values in parallel by exact reciprocal multiplication:
;;;   floor(v / 85) == (v * #xC0C0C0C1) >> 38   for all 0 <= v < 2^32.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline encode-z85-generic-sap))
(defun encode-z85-generic-sap (src n dst)
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((alpha +z85-alphabet-bytes+)
        (i 0)
        (o 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) alpha)
             (type (and fixnum unsigned-byte) i o))
    (loop while (<= (+ i 4) n)
          do (let* ((v (logior (ash (sb-sys:sap-ref-8 src i) 24)
                               (ash (sb-sys:sap-ref-8 src (+ i 1)) 16)
                               (ash (sb-sys:sap-ref-8 src (+ i 2)) 8)
                               (sb-sys:sap-ref-8 src (+ i 3))))
                    (q1 0) (r4 0)
                    (q2 0) (r3 0)
                    (q3 0) (r2 0)
                    (r0 0) (r1 0))
               (declare (type (unsigned-byte 32) v q1 q2 q3 r0 r1 r2 r3 r4))
               (multiple-value-setq (q1 r4) (floor v 85))
               (multiple-value-setq (q2 r3) (floor q1 85))
               (multiple-value-setq (q3 r2) (floor q2 85))
               (multiple-value-setq (r0 r1) (floor q3 85))
               (setf (sb-sys:sap-ref-8 dst o) (aref alpha r0)
                     (sb-sys:sap-ref-8 dst (+ o 1)) (aref alpha r1)
                     (sb-sys:sap-ref-8 dst (+ o 2)) (aref alpha r2)
                     (sb-sys:sap-ref-8 dst (+ o 3)) (aref alpha r3)
                     (sb-sys:sap-ref-8 dst (+ o 4)) (aref alpha r4))
               (incf i 4)
               (incf o 5)))
    o))
(declaim (notinline encode-z85-generic-sap))

#+(and avx512vbmi avx512dq)
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    ;; Unpack 32 bytes as 8 big-endian u32s into bits 0..31 of 8 u64 lanes.
    (sb-ext:define-load-time-global +z85-enc-unpack+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g r) (floor i 8)
                        (+ (* 4 g) (if (< r 4) (- 3 r) 0))))))

    ;; Compact bytes 0..4 of each 8-byte lane into contiguous bytes 0..39.
    (sb-ext:define-load-time-global +z85-enc-pack+
      (bytes->u8.64 (lambda (i)
                      (if (< i 40)
                          (multiple-value-bind (g r) (floor i 5)
                            (+ (* 8 g) r))
                          0))))

    (sb-ext:define-load-time-global +z85-encode-lo+
      (bytes->u8.64 (lambda (i) (aref +z85-alphabet-bytes+ i))))

    (sb-ext:define-load-time-global +z85-encode-hi+
      (bytes->u8.64 (lambda (i)
                      (let ((idx (+ 64 i)))
                        (if (< idx 85) (aref +z85-alphabet-bytes+ idx) 0))))))

  (declaim (inline %encode-z85-vector encode-z85-avx512-sap))

  (defun %encode-z85-vector (raw unpack pack lo hi inv85 k85 mask32)
    (declare (type avx512bw:u8.64 raw unpack pack lo hi)
             (type avx512f:u64.8 inv85 k85 mask32)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let* ((v (avx512f:u64.8-and
               (avx512bw:u64.8! (avx512vbmi:u8.64-permute unpack raw))
               mask32))
           (q1 (avx512f:u64.8-shiftr (avx512dq:u64.8-mullo v inv85) 38))
           (r4 (avx512f:u64.8- v (avx512dq:u64.8-mullo q1 k85)))
           (q2 (avx512f:u64.8-shiftr (avx512dq:u64.8-mullo q1 inv85) 38))
           (r3 (avx512f:u64.8- q1 (avx512dq:u64.8-mullo q2 k85)))
           (q3 (avx512f:u64.8-shiftr (avx512dq:u64.8-mullo q2 inv85) 38))
           (r2 (avx512f:u64.8- q2 (avx512dq:u64.8-mullo q3 k85)))
           (r0 (avx512f:u64.8-shiftr (avx512dq:u64.8-mullo q3 inv85) 38))
           (r1 (avx512f:u64.8- q3 (avx512dq:u64.8-mullo r0 k85)))
           (packed (avx512f:u64.8-or
                    (avx512f:u64.8-or r0 (avx512f:u64.8-shiftl r1 8))
                    (avx512f:u64.8-or
                     (avx512f:u64.8-shiftl r2 16)
                     (avx512f:u64.8-or (avx512f:u64.8-shiftl r3 24)
                                       (avx512f:u64.8-shiftl r4 32)))))
           (digits (avx512vbmi:u8.64-permute
                    pack (avx512bw:u8.64! packed))))
      (avx512vbmi:u8.64-permi2 digits lo hi)))

  (defun encode-z85-avx512-sap (src n dst)
    (declare (type sb-sys:system-area-pointer src dst)
             (type (and fixnum unsigned-byte) n)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((unpack +z85-enc-unpack+)
          (pack +z85-enc-pack+)
          (lo +z85-encode-lo+)
          (hi +z85-encode-hi+)
          (inv85 (avx512f:u64.8 #xC0C0C0C1))
          (k85 (avx512f:u64.8 85))
          (mask32 (avx512f:u64.8 #xFFFFFFFF))
          (in32 (low-bits-mask 32))
          (out40 (low-bits-mask 40))
          (i 0)
          (o 0))
      (declare (type avx512bw:u8.64 unpack pack lo hi)
               (type avx512f:u64.8 inv85 k85 mask32)
               (type (and fixnum unsigned-byte) i o))
      (loop while (<= (+ i 64) n)
            do (setf (avx512bw:u8.64-sap-ref-masked out40 dst o)
                     (%encode-z85-vector (avx512bw:u8.64-sap-ref src i)
                                         unpack pack lo hi inv85 k85 mask32))
               (incf i 32)
               (incf o 40))
      (when (<= (+ i 32) n)
        (setf (avx512bw:u8.64-sap-ref-masked out40 dst o)
              (%encode-z85-vector
               (avx512bw:u8.64-sap-ref-masked-z in32 src i)
               unpack pack lo hi inv85 k85 mask32))
        (incf i 32)
        (incf o 40))
      (let ((rem (logandc2 (- n i) 3)))
        (declare (type (and fixnum unsigned-byte) rem))
        (when (>= rem 4)
          (let ((out-bytes (* 5 (ash rem -2))))
            (declare (type (integer 0 35) out-bytes))
            (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask out-bytes) dst
                                                 o)
                  (%encode-z85-vector
                   (avx512bw:u8.64-sap-ref-masked-z (low-bits-mask rem) src i)
                   unpack pack lo hi inv85 k85 mask32))
            (incf o out-bytes))))
      o))
  (declaim (notinline encode-z85-avx512-sap)))

;;; kernels/z85-encode.cl ends here
