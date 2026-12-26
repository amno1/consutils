;;; kernels/lines-and-chars.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Lines and characters combined counting kernels (Generic, AVX2, AVX-512).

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


;;; Generic implementation

(def-swar-kernel count-lines-and-chars-ascii (sap size) :lines t :chars t)

(def-swar-kernel count-lines-and-chars-utf8 (sap size) :lines t :chars t
                 :utf8 t)

(def-swar-kernel count-lines-and-chars-utf8-strict
    (sap size &optional (init-utf8-state 0)) :lines t :chars t :utf8 'strict)


;;; AVX2 implementation

#+wc-avx2
(defun count-lines-and-chars-ascii-avx2 (sap size)
  (values (count-lines-ascii-avx2 sap size) nil size))

#+wc-avx2
(defun count-lines-and-chars-utf8-avx2 (sap size)
  (declare (type fixnum size)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (loop
    with loop-end of-type fixnum = (logandc2 size 127)
    for i of-type fixnum from 0 below loop-end by 128

    ;; masks
    with 0x0  of-type u8.32 = (u8.32 #x00)
    with 0xFF of-type u8.32 = (u8.32 #xFF)
    with 0xC0 of-type u8.32 = (u8.32 #xC0)
    with 0x80 of-type u8.32 = (u8.32 #x80)
    with 0x0A of-type u8.32 = (u8.32 #x0A)

    ;; accumulators
    with la of-type u64.4 = (u64.4 0)
    with ca of-type u64.4 = (u64.4 0)

    ;; chunks
    for c1 = (u8.32-sap-ref sap (+ i 0))
    for c2 = (u8.32-sap-ref sap (+ i 32))
    for c3 = (u8.32-sap-ref sap (+ i 64))
    for c4 = (u8.32-sap-ref sap (+ i 96))

    do
       (macrolet ((process-chunk (c)
                    `(let* ((c ,c))
                       (let* ((linep (u8.32= c 0x0A))
                              (contp (u8.32= (u8.32-and c 0xC0) 0x80))
                              (charp (u8.32-andc1 contp 0xFF)))
                         (values (u8.32-sad linep 0x0)
                                 (u8.32-sad charp 0x0))))))

         (multiple-value-bind (l c) (process-chunk c1)
           (psetf la (u64.4+ la l) ca (u64.4+ ca c)))
         (multiple-value-bind (l c) (process-chunk c2)
           (psetf la (u64.4+ la l) ca (u64.4+ ca c)))
         (multiple-value-bind (l c) (process-chunk c3)
           (psetf la (u64.4+ la l) ca (u64.4+ ca c)))
         (multiple-value-bind (l c) (process-chunk c4)
           (psetf la (u64.4+ la l) ca (u64.4+ ca c))))

    finally
       (let* ((lines (sum-lanes la))
              (chars (sum-lanes ca))
              (tlines 0) (tchars 0))
         (declare (type fixnum lines chars tlines tchars))

         (loop for j from loop-end below size
               for byte = (sb-sys:sap-ref-8 sap j)
               do
                  (when (= byte 10) (incf tlines))
                  (when (/= (logand byte #xC0) #x80) (incf tchars)))

         (return (values (the fixnum (+ lines tlines))
                         nil
                         (the fixnum (+ chars tchars)))))))

#+wc-avx2
(defun count-lines-and-chars-utf8-strict-avx2
    (sap size &optional (init-utf8-state 0))
  (declare (type fixnum size)
           (type (unsigned-byte 10) init-utf8-state)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 127))
        (utf8-state (logand init-utf8-state #x3FF))
        (v10 (u8.32 #x0A))
        (lines 0)
        (chars 0))
    (declare (type fixnum loop-end lines chars)
             (type (unsigned-byte 10) utf8-state)
             (type u8.32 v10))
    (macrolet ((chunk (off)
                 `(let ((c (u8.32-sap-ref sap (+ i ,off))))
                    (incf lines (fpopcount (u8.32-movemask (u8.32= c v10))))
                    (multiple-value-bind (end1 end2 end3 end4 valid next-state)
                        (utf8-validate-32 c utf8-state)
                      (declare (ignore end1 end2 end3 end4))
                      (setf utf8-state next-state)
                      (incf chars (fpopcount valid))))))
      (loop for i of-type fixnum from 0 below loop-end by 128 do
        (chunk 0)
        (chunk 32)
        (chunk 64)
        (chunk 96)))
    (loop for j of-type fixnum from loop-end below size
          for byte of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap j)
          do (when (= byte 10) (incf lines))
             (multiple-value-bind (end-len next-state)
                 (utf8-step-byte byte utf8-state)
               (when (> end-len 0) (incf chars))
               (setf utf8-state next-state)))
    (values lines nil chars utf8-state)))

#-wc-avx2
(progn
  (defun count-lines-and-chars-ascii-avx2 (sap size)
    (count-lines-and-chars-ascii sap size))
  (defun count-lines-and-chars-utf8-avx2 (sap size)
    (count-lines-and-chars-utf8 sap size))
  (defun count-lines-and-chars-utf8-strict-avx2
      (sap size &optional (init-utf8-state 0))
    (count-lines-and-chars-utf8-strict sap size init-utf8-state)))


;;; AVX-512 implementation

#+wc-avx512
(defun count-lines-and-chars-ascii-avx512 (sap size)
  (values (nth-value 0 (count-lines-ascii-avx512 sap size)) nil size))

#+wc-avx512
(defun count-lines-and-chars-utf8-avx512 (sap size)
  (declare (type fixnum size)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 511))
        (lf-vec +lf-vec+)
        (c0-vec +cont-c0+)
        (80-vec +cont-80+)
        (la0 0) (la1 0) (la2 0) (la3 0)
        (ca0 0) (ca1 0) (ca2 0) (ca3 0))
    (declare (type fixnum loop-end)
             (type avx512bw:u8.64 lf-vec c0-vec 80-vec)
             (type (unsigned-byte 62) la0 la1 la2 la3 ca0 ca1 ca2 ca3))
    (macrolet ((chunk (offset la ca)
                 `(let* ((c (avx512bw:u8.64-sap-ref sap (+ i ,offset)))
                         (non-cont
                          (logand #xFFFFFFFFFFFFFFFF
                                  (lognot (cont-bits-512 c c0-vec 80-vec)))))
                    (incf ,la (popcount64 (line-bits-512 c lf-vec)))
                    (incf ,ca (popcount64 non-cont)))))
      (loop for i of-type fixnum from 0 below loop-end by 512 do
        (chunk 0   la0 ca0)
        (chunk 64  la1 ca1)
        (chunk 128 la2 ca2)
        (chunk 192 la3 ca3)
        (chunk 256 la0 ca0)
        (chunk 320 la1 ca1)
        (chunk 384 la2 ca2)
        (chunk 448 la3 ca3)))
    (loop with lines of-type (unsigned-byte 64) = (+ la0 la1 la2 la3)
          with chars of-type (unsigned-byte 64) = (+ ca0 ca1 ca2 ca3)
          for j of-type fixnum from loop-end below size
          for byte = (sb-sys:sap-ref-8 sap j)
          do (when (= byte 10) (incf lines))
             (when (/= (logand byte #xC0) #x80) (incf chars))
          finally (return (values (the fixnum lines) nil
                                  (the fixnum chars))))))

#+wc-avx512
(defmacro %strict-tail (sap from size line-count chars state)
  "Count the lines and characters of the bytes FROM to SIZE at SAP one at a
time, going on from LINE-COUNT lines, CHARS characters and the UTF-8 STATE.
Return the line count, NIL, the character count and the new state."
  `(loop with lines of-type (unsigned-byte 64) = ,line-count
         for j of-type fixnum from ,from below ,size
         for byte = (sb-sys:sap-ref-8 ,sap j)
         do (when (= byte 10) (incf lines))
            (multiple-value-bind (end-len next-state)
                (utf8-step-byte byte ,state)
              (when (> end-len 0) (incf ,chars))
              (setf ,state next-state))
         finally (return (values (the fixnum lines) nil (the fixnum ,chars)
                                 ,state))))

#+wc-avx512
(defun count-lines-and-chars-utf8-strict-avx512
    (sap size &optional (init-utf8-state 0))
  (declare (type fixnum size)
           (type (unsigned-byte 10) init-utf8-state)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 511))
        (lf-vec +lf-vec+)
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
        (la0 0) (la1 0) (la2 0) (la3 0)
        (chars 0))
    (declare (type fixnum loop-end)
             (type avx512bw:u8.64 lf-vec v7f v8f v9f vbf vc1 vdf vef vf4
                   ve0 ved vf0)
             (type (unsigned-byte 10) utf8-state)
             (type (unsigned-byte 62) la0 la1 la2 la3 chars))
    (macrolet ((chunk (offset la)
                 `(let ((c (avx512bw:u8.64-sap-ref sap (+ i ,offset))))
                    (incf ,la (popcount64 (line-bits-512 c lf-vec)))
                    (multiple-value-bind (end1 end2 end3 end4 valid next-state)
                        (utf8-validate-64 c utf8-state
                                          v7f v8f v9f vbf vc1 vdf vef vf4
                                          ve0 ved vf0)
                      (declare (ignore end1 end2 end3 end4))
                      (setf utf8-state next-state)
                      (incf chars (popcount64 valid))))))
      (loop for i of-type fixnum from 0 below loop-end by 512 do
        (chunk 0   la0)
        (chunk 64  la1)
        (chunk 128 la2)
        (chunk 192 la3)
        (chunk 256 la0)
        (chunk 320 la1)
        (chunk 384 la2)
        (chunk 448 la3)))
    (%strict-tail sap loop-end size (+ la0 la1 la2 la3) chars utf8-state)))

;;; kernels/lines-and-chars.cl ends here
