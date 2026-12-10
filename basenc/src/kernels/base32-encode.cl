;;; kernels/base32-encode.cl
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

;;; Base32 and Base32hex encoders on raw memory:
;;;   (ENCODE-BASE32-xxx-SAP SRC N DST HEX)
;;; encodes N bytes at SRC into DST (8 * ceil(N / 5) bytes).  The fused
;;; line-wrapping encoder (ENCODE-BASE32-LINES-AVX512-SAP) lives alongside
;;; Base64's in kernels/base64-lines.cl.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline encode-base32-generic-sap))
(defun encode-base32-generic-sap (src n dst hex)
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((alphabet (if hex +base32hex-alphabet-bytes+ +base32-alphabet-bytes+))
        (i 0)
        (o 0)
        (acc 0)
        (bits 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) alphabet)
             (type (and fixnum unsigned-byte) i o)
             (type (unsigned-byte 16) acc)
             (type (integer 0 20) bits))
    (loop while (< i n)
          do (setf acc (logand #xFFFF (logior (ash acc 8)
                                              (sb-sys:sap-ref-8 src i))))
             (incf i)
             (incf bits 8)
             (loop while (>= bits 5)
                   do (decf bits 5)
                      (setf (sb-sys:sap-ref-8 dst o)
                            (aref alphabet (logand #x1F (ash acc (- bits)))))
                      (incf o)))
    (when (plusp bits)
      (setf (sb-sys:sap-ref-8 dst o)
            (aref alphabet (logand #x1F (ash acc (- 5 bits)))))
      (incf o))
    (let ((total (* 8 (ceiling n 5))))
      (declare (type (and fixnum unsigned-byte) total))
      (loop while (< o total)
            do (setf (sb-sys:sap-ref-8 dst o) 61)
               (incf o)))
    o))
(declaim (notinline encode-base32-generic-sap))

#+avx512vbmi
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    ;; Place 5 bytes of group g in reverse order into bytes 0..4 of qword g:
    ;; [b4 b3 b2 b1 b0 * * *] -> big-endian 40-bit value in bits 39..0.
    (sb-ext:define-load-time-global +b32-shuffle+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 8)
                        (+ (* 5 g) (if (< k 5) (- 4 k) 0))))))

    (sb-ext:define-load-time-global +b32-multishift+
      (bytes->u8.64 (lambda (i)
                      (aref #(35 30 25 20 15 10 5 0) (mod i 8)))))

    ;; Doubled 32-byte alphabets make bit 5 of VPERMB index a don't-care.
    (sb-ext:define-load-time-global +b32-lookup+
      (bytes->u8.64 (lambda (i)
                      (aref +base32-alphabet-bytes+ (logand i 31)))))

    (sb-ext:define-load-time-global +b32hex-lookup+
      (bytes->u8.64 (lambda (i)
                      (aref +base32hex-alphabet-bytes+ (logand i 31))))))

  (declaim (inline encode-base32-vector))
  (defun encode-base32-vector (v shuffle multishift lookup)
    (declare (type avx512bw:u8.64 v shuffle multishift lookup)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (avx512vbmi:u8.64-permute
     (avx512vbmi:u8.64-multishiftqb multishift
                                    (avx512vbmi:u8.64-permute shuffle v))
     lookup))

  (declaim (inline encode-base32-avx512-sap))
  (defun encode-base32-avx512-sap (src n dst hex)
    (declare (type sb-sys:system-area-pointer src dst)
             (type (and fixnum unsigned-byte) n)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((shuffle +b32-shuffle+)
          (multishift +b32-multishift+)
          (lookup (if hex +b32hex-lookup+ +b32-lookup+))
          (i 0)
          (o 0))
      (declare (type avx512bw:u8.64 shuffle multishift lookup)
               (type (and fixnum unsigned-byte) i o))
      (macrolet ((block-at (in out)
                   `(setf (avx512bw:u8.64-sap-ref dst (+ o ,out))
                          (encode-base32-vector
                           (avx512bw:u8.64-sap-ref src (+ i ,in))
                           shuffle multishift lookup))))
        ;; 4 blocks per round: 4*40 = 160 input bytes; last load reads +120..+184.
        (loop while (<= (+ i 184) n)
              do (block-at 0 0)
                 (block-at 40 64)
                 (block-at 80 128)
                 (block-at 120 192)
                 (incf i 160)
                 (incf o 256))
        (loop while (<= (+ i 64) n)
              do (block-at 0 0)
                 (incf i 40)
                 (incf o 64)))
      (loop
        (let ((r (min 40 (- n i))))
          (declare (type (integer 0 40) r))
          (when (zerop r) (return))
          (let* ((in (avx512bw:u8.64-sap-ref-masked-z (low-bits-mask r) src i))
                 (chars (encode-base32-vector in shuffle multishift lookup))
                 (produced (ceiling (* 8 r) 5))
                 (total (* 8 (ceiling r 5))))
            (declare (type (integer 0 64) produced total))
            (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask produced)
                                                 dst o)
                  chars)
            (loop for k of-type fixnum from produced below total
                  do (setf (sb-sys:sap-ref-8 dst (+ o k)) 61))
            (incf o total)
            (incf i r))))
      o))
  (declaim (notinline encode-base32-avx512-sap)))

;;; kernels/base32-encode.cl ends here
