;;; kernels/chars.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Character counting kernels (Generic, AVX2, AVX-512) for ASCII,
;;; lenient UTF-8, and strict UTF-8.

;;; Author: Arthur Miller <arthur.miller@live.com>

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

#-sbcl
(error "This file requires SBCL compiler.")

(in-package :wordcount.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Generic SWAR implementation

(defun count-chars-ascii (sap size)
  (declare (ignore sap)
           (type fixnum size)
           (optimize (speed 3) (safety 1)))
  (values nil nil size))

(def-swar-kernel count-chars-utf8 (sap size) :chars t :utf8 t)

(def-swar-kernel count-chars-utf8-strict
                 (sap size &optional (init-utf8-state 0))
  :chars t :utf8 'strict)


;;; AVX2 implementation

(defun count-chars-ascii-avx2 (sap size)
  (declare (ignore sap)
           (type fixnum size)
           (optimize (speed 3) (safety 1)))
  (values nil nil size))

#+wc-avx2
(defun count-chars-utf8-avx2 (sap size)
  (declare (type fixnum size)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (loop
    with loop-end of-type fixnum = (logandc2 size 255)
    for i of-type fixnum from 0 below loop-end by 256
    with 0x0 of-type u8.32 = (u8.32 #x00)
    with 0xC of-type u8.32 = (u8.32 #xC0)
    with 0x8 of-type u8.32 = (u8.32 #x80)
    with 0xF of-type u8.32 = (u8.32 #xFF)
    with a1 of-type u64.4 = (u64.4 0)
    with a2 of-type u64.4 = (u64.4 0)
    with a3 of-type u64.4 = (u64.4 0)
    with a4 of-type u64.4 = (u64.4 0)
    with a5 of-type u64.4 = (u64.4 0)
    with a6 of-type u64.4 = (u64.4 0)
    with a7 of-type u64.4 = (u64.4 0)
    with a8 of-type u64.4 = (u64.4 0)

    for c1 of-type u8.32 = (u8.32-sap-ref sap (+ i 0))
    for c2 of-type u8.32 = (u8.32-sap-ref sap (+ i 32))
    for c3 of-type u8.32 = (u8.32-sap-ref sap (+ i 64))
    for c4 of-type u8.32 = (u8.32-sap-ref sap (+ i 96))
    for c5 of-type u8.32 = (u8.32-sap-ref sap (+ i 128))
    for c6 of-type u8.32 = (u8.32-sap-ref sap (+ i 160))
    for c7 of-type u8.32 = (u8.32-sap-ref sap (+ i 192))
    for c8 of-type u8.32 = (u8.32-sap-ref sap (+ i 224))
    do
       (macrolet ((process-chunk (chunk)
                    `(let* ((chunk ,chunk))
                       (let* ((contp (u8.32= (u8.32-and chunk 0xC) 0x8))
                              (charp (u8.32-andc1 contp 0xF)))
                         (u8.32-sad charp 0x0)))))
         (setf a1 (u64.4+ a1 (process-chunk c1)))
         (setf a2 (u64.4+ a2 (process-chunk c2)))
         (setf a3 (u64.4+ a3 (process-chunk c3)))
         (setf a4 (u64.4+ a4 (process-chunk c4)))
         (setf a5 (u64.4+ a5 (process-chunk c5)))
         (setf a6 (u64.4+ a6 (process-chunk c6)))
         (setf a7 (u64.4+ a7 (process-chunk c7)))
         (setf a8 (u64.4+ a8 (process-chunk c8))))
    finally
       (let* ((sum (u64.4+ a1 a2 a3 a4 a5 a6 a7 a8))
              (chars (sum-lanes sum))
              (tail  (loop for j from loop-end below size
                           count (/= (logand (sb-sys:sap-ref-8 sap j) #xC0)
                                     #x80))))
         (declare (type fixnum chars tail))
         (return (values nil nil (the fixnum (+ chars tail)))))))

#+wc-avx2
(defun count-chars-utf8-strict-avx2 (sap size &optional (init-utf8-state 0))
  (declare (type fixnum size)
           (type (unsigned-byte 10) init-utf8-state)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 127))
        (utf8-state (logand init-utf8-state #x3FF))
        (chars 0))
    (declare (type fixnum loop-end chars)
             (type (unsigned-byte 10) utf8-state))
    (macrolet ((chunk (off)
                 `(multiple-value-bind (end1 end2 end3 end4 valid next-state)
                      (utf8-validate-32 (u8.32-sap-ref sap (+ i ,off))
                                        utf8-state)
                    (declare (ignore end1 end2 end3 end4))
                    (setf utf8-state next-state)
                    (incf chars (fpopcount valid)))))
      (loop for i of-type fixnum from 0 below loop-end by 128 do
        (chunk 0)
        (chunk 32)
        (chunk 64)
        (chunk 96)))
    (loop for j of-type fixnum from loop-end below size
          do (multiple-value-bind (end-len next-state)
                 (utf8-step-byte (sb-sys:sap-ref-8 sap j) utf8-state)
               (when (> end-len 0) (incf chars))
               (setf utf8-state next-state)))
    (values nil nil chars utf8-state)))

#-wc-avx2
(progn
  (defun count-chars-utf8-avx2 (sap size)
    (count-chars-utf8 sap size))
  (defun count-chars-utf8-strict-avx2 (sap size &optional (init-utf8-state 0))
    (count-chars-utf8-strict sap size init-utf8-state)))


;;; AVX-512 implementation

#+wc-avx512
(defun count-chars-ascii-avx512 (sap size)
  (declare (ignore sap))
  (values nil nil size))

#+wc-avx512
(defun count-chars-utf8-avx512 (sap size)
  (declare (type fixnum size)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 511))
        (c0-vec +cont-c0+)
        (80-vec +cont-80+)
        (ca0 0) (ca1 0) (ca2 0) (ca3 0))
    (declare (type fixnum loop-end)
             (type avx512bw:u8.64 c0-vec 80-vec)
             (type (unsigned-byte 62) ca0 ca1 ca2 ca3))
    (macrolet ((chunk (offset ca)
                 `(let* ((c (avx512bw:u8.64-sap-ref sap (+ i ,offset)))
                         (non-cont (logand #xFFFFFFFFFFFFFFFF
                                           (lognot (cont-bits-512 c c0-vec
                                                                  80-vec)))))
                    (incf ,ca (popcount64 non-cont)))))
      (loop for i of-type fixnum from 0 below loop-end by 512 do
        (chunk 0   ca0)
        (chunk 64  ca1)
        (chunk 128 ca2)
        (chunk 192 ca3)
        (chunk 256 ca0)
        (chunk 320 ca1)
        (chunk 384 ca2)
        (chunk 448 ca3)))
    (loop with chars of-type (unsigned-byte 64) = (+ ca0 ca1 ca2 ca3)
          for j of-type fixnum from loop-end below size
          when (/= (logand (sb-sys:sap-ref-8 sap j) #xC0) #x80)
          do (incf chars)
          finally (return (values nil nil (the fixnum chars))))))

#+wc-avx512
(defun count-chars-utf8-strict-avx512 (sap size &optional (init-utf8-state 0))
  (declare (type fixnum size)
           (type (unsigned-byte 10) init-utf8-state)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 511))
        (v7f +utf8-v7f+)
        (v8f +utf8-v8f+)
        (v9f +utf8-v9f+)
        (vbf +utf8-vbf+)
        (vc1 +utf8-vc1+)
        (vdf +utf8-vdf+)
        (vef +utf8-vef+)
        (vf4 +utf8-vf4+)
        (ve0 +utf8-ve0+)
        (ved +utf8-ved+)
        (vf0 +utf8-vf0+)
        (utf8-state (logand init-utf8-state #x3FF))
        (chars 0))
    (declare (type fixnum loop-end)
             (type avx512bw:u8.64 v7f v8f v9f vbf vc1 vdf vef vf4 ve0 ved vf0)
             (type (unsigned-byte 10) utf8-state)
             (type (unsigned-byte 62) chars))
    (macrolet ((chunk (offset)
                 `(multiple-value-bind (end1 end2 end3 end4 valid next-state)
                      (utf8-validate-64
                       (avx512bw:u8.64-sap-ref sap (+ i ,offset))
                       utf8-state v7f v8f v9f vbf vc1 vdf vef vf4 ve0 ved vf0)
                    (declare (ignore end1 end2 end3 end4))
                    (setf utf8-state next-state)
                    (incf chars (popcount64 valid)))))
      (loop for i of-type fixnum from 0 below loop-end by 512 do
        (chunk 0)
        (chunk 64)
        (chunk 128)
        (chunk 192)
        (chunk 256)
        (chunk 320)
        (chunk 384)
        (chunk 448)))
    (loop for j of-type fixnum from loop-end below size
          do (multiple-value-bind (end-len next-state)
                 (utf8-step-byte (sb-sys:sap-ref-8 sap j) utf8-state)
               (when (> end-len 0) (incf chars))
               (setf utf8-state next-state)))
    (values nil nil (the fixnum chars) utf8-state)))

;;; kernels/chars.cl ends here
