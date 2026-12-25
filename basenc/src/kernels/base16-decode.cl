;;; kernels/base16-decode.cl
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

;;; AVX-512 VBMI Base16 (hex) decoder:
;;; 64 hex chars -> 32 bytes (or 128 hex chars -> 64 bytes when two clean
;;; blocks appear back to back). Accepts 0-9, A-F, a-f matching GNU basenc.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+avx512vbmi
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (defun %hex-decode-half (half)
      (bytes->u8.64 (lambda (i)
                      (let ((c (+ i (* 64 half))))
                        (cond ((<= 48 c 57) (- c 48))
                              ((<= 65 c 70) (- c 55))
                              ((<= 97 c 102) (- c 87))
                              (t 255))))))

    (sb-ext:define-load-time-global +b16-dec-lo+ (%hex-decode-half 0))
    (sb-ext:define-load-time-global +b16-dec-hi+ (%hex-decode-half 1))

    (sb-ext:define-load-time-global +b16-dec-mul-bytes+
      (avx512bw:s8.64!
       (bytes->u8.64 (lambda (i) (if (evenp i) 16 1)))))

    (sb-ext:define-load-time-global +b16-dec-pack+
      (bytes->u8.64 (lambda (i) (if (< i 32) (* 2 i) 0))))

    (sb-ext:define-load-time-global +b16-dec-pack-pair+
      (bytes->u8.64 (lambda (i)
                      (if (< i 32)
                          (* 2 i)
                          (+ 64 (* 2 (- i 32))))))))

  (declaim (inline %decode-16-vector %decode-16-clean-pairs
                   %decode-16-without %decode-16-partial
                   decode-base16-avx512-sap))

  (defun %decode-16-vector (digits mul-bytes pack)
    (declare (type avx512bw:u8.64 digits pack)
             (type avx512bw:s8.64 mul-bytes)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (avx512vbmi:u8.64-permute
     pack
     (avx512bw:u8.64! (avx512bw:s16.32-maddubs digits mul-bytes))))

  (defun %decode-16-clean-pairs (in i n out o lo hi mul-bytes pack-pair)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i n o)
             (type avx512bw:u8.64 lo hi pack-pair)
             (type avx512bw:s8.64 mul-bytes)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (loop while (<= (+ i 128) n)
          do (let* ((v1 (avx512bw:u8.64-sap-ref in i))
                    (v2 (avx512bw:u8.64-sap-ref in (+ i 64)))
                    (d1 (avx512vbmi:u8.64-permi2 v1 lo hi))
                    (d2 (avx512vbmi:u8.64-permi2 v2 lo hi)))
               (unless (zerop (%decode-bad-bytes v1 d1 v2 d2))
                 (return))
               (let ((w1 (avx512bw:u8.64! (avx512bw:s16.32-maddubs d1
                                                                   mul-bytes)))
                     (w2 (avx512bw:u8.64!
                          (avx512bw:s16.32-maddubs d2 mul-bytes))))
                 (setf (avx512bw:u8.64-sap-ref out o)
                       (avx512vbmi:u8.64-permi2 pack-pair w1 w2)))
               (incf i 128)
               (incf o 64)))
    (values i o))

  (defun %decode-16-without (k digits mul-bytes pack drop)
    (declare (type (integer 0 62) k)
             (type avx512bw:u8.64 digits pack)
             (type avx512bw:s8.64 mul-bytes)
             (type (simple-array (unsigned-byte 8) (4096)) drop)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (%decode-16-vector
     (avx512vbmi:u8.64-permute (avx512bw:u8.64-aref drop (* 64 k)) digits)
     mul-bytes pack))

  (defun %decode-16-partial (in i out o k digits mul-bytes pack)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i o)
             (type (integer 0 63) k)
             (type avx512bw:u8.64 digits pack)
             (type avx512bw:s8.64 mul-bytes)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let* ((q (logandc2 k 1))
           (bytes (ash q -1))
           (newline (= (sb-sys:sap-ref-8 in (+ i k)) 10)))
      (declare (type (integer 0 62) q) (type (integer 0 31) bytes))
      (when (plusp q)
        (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask bytes) out o)
              (%decode-16-vector digits mul-bytes pack))
        (incf i q)
        (incf o bytes))
      (cond
        ((and newline (= q k)) (values (1+ i) o t))
        (t (values i o (and newline (plusp q)))))))

  (defun decode-base16-avx512-sap (in i n out o)
    (declare (type sb-sys:system-area-pointer in out)
             (type (and fixnum unsigned-byte) i n o)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((lo +b16-dec-lo+)
          (hi +b16-dec-hi+)
          (mul-bytes +b16-dec-mul-bytes+)
          (pack +b16-dec-pack+)
          (pack-pair +b16-dec-pack-pair+)
          (drop +drop-byte-table+)
          (mask32 (low-bits-mask 32))
          (mask31 (low-bits-mask 31))
          (clean 0))
      (declare (type avx512bw:u8.64 lo hi pack pack-pair)
               (type avx512bw:s8.64 mul-bytes)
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
                       (setf (avx512bw:u8.64-sap-ref-masked mask32 out o)
                             (%decode-16-vector digits mul-bytes pack))
                       (incf i 64)
                       (incf o 32)
                       (if (= clean 1)
                           (progn
                             (setf clean 0)
                             (multiple-value-setq (i o)
                               (%decode-16-clean-pairs in i n out o lo hi
                                                       mul-bytes pack-pair)))
                           (setf clean 1)))
                     (let ((k (sb-kernel:count-trailing-zeros bad)))
                       (declare (type (integer 0 63) k))
                       (setf clean 0)
                       (if (and (<= k 62)
                                (= (sb-sys:sap-ref-8 in (+ i k)) 10)
                                (zerop (logand bad (1- bad)
                                               #x7fffffffffffffff)))
                           (progn
                             (setf (avx512bw:u8.64-sap-ref-masked mask31 out o)
                                   (%decode-16-without k digits mul-bytes pack
                                                       drop))
                             (incf i 63)
                             (incf o 31))
                           (multiple-value-bind (ni no continue-p)
                               (%decode-16-partial in i out o k digits
                                                   mul-bytes pack)
                             (setf i ni o no)
                             (unless continue-p (return))))))))
      (values i o)))

  (declaim (notinline decode-base16-avx512-sap)))

;;; kernels/base16-decode.cl ends here
