;;; kernels/base2-encode.cl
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
;;; Base2 encoding with AVX-512 VBMI. Eight input bytes become 64 digits: each
;;; byte is copied eight times with VPERMB, each copy keeps one of its bits,
;;; and that bit, brought down to 0 or 1, is added to `0'.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+avx512vbmi
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:define-load-time-global +b2-spread+
    (bytes->u8.64 (lambda (i) (floor i 8))))
  (sb-ext:define-load-time-global +b2-bits-msb+
    (bytes->u8.64 (lambda (i) (ash 128 (- (mod i 8))))))
  (sb-ext:define-load-time-global +b2-bits-lsb+
    (bytes->u8.64 (lambda (i) (ash 1 (mod i 8))))))

#+avx512vbmi
(defun encode-base2-avx512-sap (src n dst msb-first)
  "Encode the whole groups of 8 bytes among the N bytes at SRC as base2 digits,
highest bit first if MSB-FIRST, into DST.  Returns the number of bytes
encoded."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((spread +b2-spread+)
        (bits (if msb-first +b2-bits-msb+ +b2-bits-lsb+))
        (one (avx512bw:u8.64 1))
        (zero-digit (avx512bw:u8.64 48))
        (whole (logandc2 n 7)))
    (declare (type avx512bw:u8.64 spread bits one zero-digit))
    (loop for i of-type fixnum from 0 below whole by 8
          for o of-type (and fixnum unsigned-byte) from 0 by 64
          do (let ((copies (avx512vbmi:u8.64-permute
                            spread
                            ;; The 8 bytes, over and over.
                            (avx512bw:u8.64!
                             (avx512bw:u64.8 (sb-sys:sap-ref-64 src i))))))
               (setf (avx512bw:u8.64-sap-ref dst o)
                     (avx512bw:u8.64+
                      zero-digit
                      (avx512bw:u8.64-min
                       one (avx512bw:u8.64-and copies bits))))))
    whole))

;;; kernels/base2-encode.cl ends here
