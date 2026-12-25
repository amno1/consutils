;;; kernels/base2-decode.cl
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

;;; AVX-512 BW/VBMI Base2 (MSBF and LSBF) decoder:
;;; Validates 64 ASCII '0'/'1' bytes with ((b & #xFE) == #x30) -> VPCMPEQB '1'
;;; -> KMOVQ into 8 decoded octets.  Stops before partial-byte tails, invalid
;;; digits, or multi-newline clusters so the portable decoder finishes.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+avx512vbmi
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    ;; Reverse bytes within each 8-byte lane so bit 7 (LSB of k-mask byte 0)
    ;; maps to the first MSBF character and bit 0 to the eighth.
    (sb-ext:define-load-time-global +b2-rev8+
      (bytes->u8.64 (lambda (i) (logxor i 7)))))

  (declaim (inline %b2-invalid-mask %b2-pack-64 %b2-lone-newline-p
                   %decode-2-partial decode-base2-avx512-sap))

  (defun %b2-invalid-mask (v fe c48)
    "64-bit mask with bit k = 1 iff byte k of V is neither '0' nor '1'."
    (declare (type avx512bw:u8.64 v fe c48)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (avx512bw:m8.64-value
     (avx512bw:u8.64-mask/= (avx512bw:u8.64-and v fe) c48)))

  (defun %b2-pack-64 (v msb-first c49 rev8)
    "Pack 64 validated '0'/'1' bytes in V into an unsigned 64-bit octet word."
    (declare (type avx512bw:u8.64 v c49 rev8)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (avx512bw:m8.64-value
     (avx512bw:u8.64-mask=
      (if msb-first (avx512vbmi:u8.64-permute rev8 v) v)
      c49)))

  (defun %b2-lone-newline-p (in i bad k)
    (declare (type sb-sys:system-area-pointer in)
             (type (and fixnum unsigned-byte) i)
             (type (unsigned-byte 64) bad)
             (type (integer 0 63) k)
             (optimize (speed 3) (safety 1)))
    (and (<= k 56)
         (= (sb-sys:sap-ref-8 in (+ i k)) 10)
         (zerop (logand bad (1- bad) #x01ffffffffffffff))))

  (defun %decode-2-partial (in i out o k v msb-first c49 rev8)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i o)
             (type (integer 0 63) k)
             (type avx512bw:u8.64 v c49 rev8)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let* ((q (logandc2 k 7))
           (bytes (ash q -3))
           (newline (= (sb-sys:sap-ref-8 in (+ i k)) 10)))
      (declare (type (integer 0 56) q) (type (integer 0 7) bytes))
      (when (plusp bytes)
        (let ((packed (%b2-pack-64 v msb-first c49 rev8)))
          (declare (type (unsigned-byte 64) packed))
          (dotimes (j bytes)
            (setf (sb-sys:sap-ref-8 out (+ o j))
                  (ldb (byte 8 (* 8 j)) packed))))
        (incf i q)
        (incf o bytes))
      (cond
        ((and newline (= q k)) (values (1+ i) o t))
        (t (values i o (and newline (plusp q)))))))

  (defun decode-base2-avx512-sap (in i n out o msb-first)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i n o)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((fe (avx512bw:u8.64 #xFE))
          (c48 (avx512bw:u8.64 48))
          (c49 (avx512bw:u8.64 49))
          (rev8 +b2-rev8+)
          (drop +drop-byte-table+)
          (clean 0))
      (declare (type avx512bw:u8.64 fe c48 c49 rev8)
               (type (simple-array (unsigned-byte 8) (4096)) drop)
               (type (integer 0 1) clean))
      (loop while (<= (+ i 64) n)
            do (let* ((v (avx512bw:u8.64-sap-ref in i))
                      (bad (%b2-invalid-mask v fe c48)))
                 (declare (type (unsigned-byte 64) bad))
                 (if (zerop bad)
                     (progn
                       (setf (sb-sys:sap-ref-64 out o)
                             (%b2-pack-64 v msb-first c49 rev8))
                       (incf i 64)
                       (incf o 8)
                       (if (= clean 1)
                           (progn
                             (setf clean 0)
                             (loop while (<= (+ i 128) n)
                                   do (let* ((v1 (avx512bw:u8.64-sap-ref in i))
                                             (v2 (avx512bw:u8.64-sap-ref
                                                  in (+ i 64)))
                                             (b1 (%b2-invalid-mask v1 fe c48))
                                             (b2 (%b2-invalid-mask v2 fe c48)))
                                        (unless (zerop (logior b1 b2))
                                          (return))
                                        (setf (sb-sys:sap-ref-64 out o)
                                              (%b2-pack-64 v1 msb-first c49
                                                           rev8)
                                              (sb-sys:sap-ref-64 out (+ o 8))
                                              (%b2-pack-64 v2 msb-first c49
                                                           rev8))
                                        (incf i 128)
                                        (incf o 16))))
                           (setf clean 1)))
                     (let ((k (sb-kernel:count-trailing-zeros bad)))
                       (declare (type (integer 0 63) k))
                       (setf clean 0)
                       (if (%b2-lone-newline-p in i bad k)
                           (let* ((shifted (avx512vbmi:u8.64-permute
                                            (avx512bw:u8.64-aref drop (* 64 k))
                                            v))
                                  (packed (%b2-pack-64 shifted msb-first
                                                       c49 rev8)))
                             (declare (type (unsigned-byte 64) packed))
                             ;; Byte k was dropped; first 56 bytes hold 7
                             ;; octets.
                             (dotimes (j 7)
                               (setf (sb-sys:sap-ref-8 out (+ o j))
                                     (ldb (byte 8 (* 8 j)) packed)))
                             (incf i 57)
                             (incf o 7))
                           (multiple-value-bind (ni no more)
                               (%decode-2-partial in i out o k v msb-first
                                                  c49 rev8)
                             (setf i ni o no)
                             (unless more (return))))))))
      (values i o)))

  (declaim (notinline decode-base2-avx512-sap)))

;;; kernels/base2-decode.cl ends here
