;;; kernels/base64-encode.cl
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

;;; Base64 encoders working on raw memory. (ENCODE-BASE64-xxx-SAP SRC N DST URL)
;;; encodes the N bytes at SRC into DST, padding the last group with `=', and
;;; returns the number of bytes written, which is 4 * ceil(N / 3). DST needs
;;; that many bytes; nothing outside [DST, DST + result) is written and nothing
;;; outside [SRC, SRC + N) is read. URL selects the URL-safe alphabet.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Portable kernel: one 4-byte load and two 16-bit table lookups per 3 bytes.

;;; The kernels keep their inline expansion for ENCODE-BASE64-ARRAY, whose input
;;; is small as often as not: a SAP handed to a function that is not inlined has
;;; to be boxed, which costs more than encoding a small input.  Everywhere else
;;; they are called, and not inlined, as inlining them in the file descriptor
;;; driver made that one slower.
(declaim (inline encode-base64-generic-sap))
(defun encode-base64-generic-sap (src n dst url)
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((pairs (if url +base64url-pairs+ +base64-pairs+))
        (i 0)
        (o 0))
    (declare (type pair-table pairs)
             (type (and fixnum unsigned-byte) i o))
    ;; While a 4-byte load stays inside the input.
    (loop while (<= (+ i 4) n)
          do (let* ((w (sb-sys:sap-ref-32 src i))
                    (v (logior (ash (logand w #xff) 16)
                               (logand w #xff00)
                               (logand (ash w -16) #xff))))
               (declare (type (unsigned-byte 32) w)
                        (type (unsigned-byte 24) v))
               (setf (sb-sys:sap-ref-16 dst o) (aref pairs (ash v -12))
                     (sb-sys:sap-ref-16 dst (+ o 2))
                     (aref pairs (logand v #xfff)))
               (incf i 3)
               (incf o 4)))
    ;; At most 3 bytes left: up to one full group, or one padded group.
    (let ((rest (- n i)))
      (declare (type (integer 0 3) rest))
      (when (plusp rest)
        (let* ((b0 (sb-sys:sap-ref-8 src i))
               (b1 (if (> rest 1) (sb-sys:sap-ref-8 src (+ i 1)) 0))
               (b2 (if (> rest 2) (sb-sys:sap-ref-8 src (+ i 2)) 0))
               (v (logior (ash b0 16) (ash b1 8) b2)))
          (declare (type (unsigned-byte 24) v))
          (setf (sb-sys:sap-ref-16 dst o) (aref pairs (ash v -12)))
          (if (> rest 1)
              (setf (sb-sys:sap-ref-8 dst (+ o 2))
                    (logand (aref pairs (logand v #xfff)) #xff))
              (setf (sb-sys:sap-ref-8 dst (+ o 2)) 61))
          (setf (sb-sys:sap-ref-8 dst (+ o 3))
                (if (> rest 2) (ash (aref pairs (logand v #xfff)) -8) 61))
          (incf o 4))))
    o))
(declaim (notinline encode-base64-generic-sap))


;;; AVX-512 VBMI kernel

#+avx512vbmi
(declaim (inline encode-vector))

#+avx512vbmi
(defun encode-vector (v shuffle multishift lookup)
  "The 48 bytes at the start of V as 64 base64 characters."
  (declare (type avx512bw:u8.64 v shuffle multishift lookup)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (avx512vbmi:u8.64-permute
   (avx512vbmi:u8.64-multishiftqb multishift
                                  (avx512vbmi:u8.64-permute shuffle v))
   lookup))

#+avx512vbmi
(declaim (inline low-bits-mask))

#+avx512vbmi
(defun low-bits-mask (k)
  "A mask with the K lowest of 64 bits set."
  (declare (type (integer 0 64) k)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (avx512bw:m8.64
   (if (= k 64)
       #xffffffffffffffff
       (the (unsigned-byte 64) (1- (the (unsigned-byte 64) (ash 1 k)))))))

#+avx512vbmi
(declaim (inline encode-base64-avx512-sap))

#+avx512vbmi
(defun encode-base64-avx512-sap (src n dst url)
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((shuffle +b64-shuffle+)
        (multishift +b64-multishift+)
        (lookup (if url +b64url-lookup+ +b64-lookup+))
        (i 0)
        (o 0))
    (declare (type avx512bw:u8.64 shuffle multishift lookup)
             (type (and fixnum unsigned-byte) i o))
    (macrolet ((block-at (in out)
                 ;; An unmasked load reads 64 bytes of which 48 are used.
                 `(setf (avx512bw:u8.64-sap-ref dst (+ o ,out))
                        (encode-vector (avx512bw:u8.64-sap-ref src (+ i ,in))
                                       shuffle multishift lookup))))
      ;; Four blocks per round; the last load ends 16 bytes after its block.
      (loop while (<= (+ i 208) n)
            do (block-at 0 0)
               (block-at 48 64)
               (block-at 96 128)
               (block-at 144 192)
               (incf i 192)
               (incf o 256))
      (loop while (<= (+ i 64) n)
            do (block-at 0 0)
               (incf i 48)
               (incf o 64)))
    ;; Fewer than 64 bytes are left, so masked loads and stores from here on.
    (loop
      (let ((r (min 48 (- n i))))
        (declare (type (integer 0 48) r))
        (when (zerop r) (return))
        (let* ((in (avx512bw:u8.64-sap-ref-masked-z (low-bits-mask r) src i))
               (chars (encode-vector in shuffle multishift lookup)))
          ;; characters before padding
          (let ((produced (floor (+ (* 4 r) 2) 3)))
            (declare (type (integer 0 64) produced))
            (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask produced) dst
                                                 o) chars)
            (let ((total (* 4 (floor (+ r 2) 3))))
              (declare (type (integer 0 64) total))
              (loop for k of-type fixnum from produced below total
                    do (setf (sb-sys:sap-ref-8 dst (+ o k)) 61))
              (incf o total)
              (incf i r))))))
    o))

#+avx512vbmi
(declaim (notinline encode-base64-avx512-sap))

;;; kernels/base64-encode.cl ends here
