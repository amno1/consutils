;;; kernels/base16-encode.cl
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

;;; Base16 (hex) encoders working on raw memory:
;;;   (ENCODE-BASE16-xxx-SAP SRC N DST)
;;; encodes N bytes at SRC into 2*N uppercase hex characters at DST.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (type (simple-array (unsigned-byte 16) (256)) +hex-pairs+))
(sb-ext:define-load-time-global +hex-pairs+
    (let ((table (make-array 256 :element-type '(unsigned-byte 16))))
      (dotimes (b 256 table)
        (setf (aref table b)
              (logior (aref +base16-alphabet-bytes+ (ash b -4))
                      (ash (aref +base16-alphabet-bytes+ (logand b 15)) 8))))))

(declaim (inline encode-base16-generic-sap))
(defun encode-base16-generic-sap (src n dst)
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((pairs +hex-pairs+))
    (declare (type (simple-array (unsigned-byte 16) (256)) pairs))
    (dotimes (i n (* 2 n))
      (setf (sb-sys:sap-ref-16 dst (* 2 i))
            (aref pairs (sb-sys:sap-ref-8 src i))))))
(declaim (notinline encode-base16-generic-sap))

#+avx512vbmi
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:define-load-time-global +b16-lookup+
      (bytes->u8.64 (lambda (i)
                      (if (< i 16) (aref +base16-alphabet-bytes+ i) 0))))

    ;; Interleave hi (0..63) and lo (64..127) bytes in linear order:
    ;; first half = [0, 64, 1, 65, ..., 31, 95]
    (sb-ext:define-load-time-global +b16-interleave-lo+
      (bytes->u8.64 (lambda (i)
                      (if (evenp i)
                          (ash i -1)
                          (+ 64 (ash i -1))))))

    ;; second half = [32, 96, 33, 97, ..., 63, 127]
    (sb-ext:define-load-time-global +b16-interleave-hi+
      (bytes->u8.64 (lambda (i)
                      (+ 32 (if (evenp i)
                                (ash i -1)
                                (+ 64 (ash i -1))))))))

  (declaim (inline encode-base16-avx512-sap))
  (defun encode-base16-avx512-sap (src n dst)
    (declare (type sb-sys:system-area-pointer src dst)
             (type (and fixnum unsigned-byte) n)
             (optimize (speed 3) (safety 1))
             (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((lookup +b16-lookup+)
          (inter-lo +b16-interleave-lo+)
          (inter-hi +b16-interleave-hi+)
          (nibble-mask (avx512bw:u8.64 #x0f))
          (pairs +hex-pairs+)
          (i 0)
          (o 0))
      (declare (type avx512bw:u8.64 lookup inter-lo inter-hi nibble-mask)
               (type (simple-array (unsigned-byte 16) (256)) pairs)
               (type (and fixnum unsigned-byte) i o))
      (macrolet ((block-at (in out)
                   `(let* ((v (avx512bw:u8.64-sap-ref src (+ i ,in)))
                           (lo (avx512bw:u8.64-and v nibble-mask))
                           (hi (avx512bw:u8.64-and
                                (avx512bw:u8.64!
                                 (avx512bw:u16.32-shiftr (avx512bw:u16.32! v)
                                                         4))
                                nibble-mask))
                           (enc-hi (avx512vbmi:u8.64-permute hi lookup))
                           (enc-lo (avx512vbmi:u8.64-permute lo lookup)))
                      (setf (avx512bw:u8.64-sap-ref dst (+ o ,out))
                            (avx512vbmi:u8.64-permi2 inter-lo enc-hi enc-lo)
                            (avx512bw:u8.64-sap-ref dst (+ o ,(+ out 64)))
                            (avx512vbmi:u8.64-permi2 inter-hi enc-hi
                                                     enc-lo)))))
        (loop while (<= (+ i 128) n)
              do (block-at 0 0)
                 (block-at 64 128)
                 (incf i 128)
                 (incf o 256))
        (loop while (<= (+ i 64) n)
              do (block-at 0 0)
                 (incf i 64)
                 (incf o 128)))
      (loop while (< i n)
            do (setf (sb-sys:sap-ref-16 dst o)
                     (aref pairs (sb-sys:sap-ref-8 src i)))
               (incf i)
               (incf o 2))
      o))
  (declaim (notinline encode-base16-avx512-sap)))

;;; kernels/base16-encode.cl ends here
