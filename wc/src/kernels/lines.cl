;;; kernels/lines.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Line counting kernels (Generic, AVX2, AVX-512).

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

(declaim (inline count-lines count-lines-ascii count-lines-utf8
                 count-lines-avx2 count-lines-ascii-avx2 count-lines-utf8-avx2
                 #+wc-avx512 count-lines-512
                 #+wc-avx512 count-lines-avx512
                 #+wc-avx512 count-lines-ascii-avx512
                 #+wc-avx512 count-lines-utf8-avx512))


;;; Generic SWAR implementation

(def-swar-kernel count-lines (sap size) :lines t)

(defun count-lines-ascii (sap size)
  (count-lines sap size))

(defun count-lines-utf8 (sap size)
  (count-lines sap size))


;;; AVX2 implementation

#+wc-avx2
(progn
  (defun count-lines-ascii-avx2 (sap size)
    (declare (type fixnum size)
             (type sb-sys:system-area-pointer sap)
             (optimize (speed 3) (safety 1)))
    (loop
      with loop-end of-type fixnum = (logandc2 size 255)
      for i of-type fixnum from 0 below loop-end by 256
      with 0x0A of-type u8.32 = (u8.32 #x0A)
      with 0x0  of-type u8.32 = (u8.32 #x00)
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
         (setf a1 (u64.4+ a1 (u8.32-sad (u8.32= c1 0x0A) 0x0)))
         (setf a2 (u64.4+ a2 (u8.32-sad (u8.32= c2 0x0A) 0x0)))
         (setf a3 (u64.4+ a3 (u8.32-sad (u8.32= c3 0x0A) 0x0)))
         (setf a4 (u64.4+ a4 (u8.32-sad (u8.32= c4 0x0A) 0x0)))
         (setf a5 (u64.4+ a5 (u8.32-sad (u8.32= c5 0x0A) 0x0)))
         (setf a6 (u64.4+ a6 (u8.32-sad (u8.32= c6 0x0A) 0x0)))
         (setf a7 (u64.4+ a7 (u8.32-sad (u8.32= c7 0x0A) 0x0)))
         (setf a8 (u64.4+ a8 (u8.32-sad (u8.32= c8 0x0A) 0x0)))
      finally
         (let* ((sum (u64.4+ a1 a2 a3 a4 a5 a6 a7 a8))
                (lines (sum-lanes sum))
                (tail  (loop for j from loop-end below size
                             count (= (sb-sys:sap-ref-8 sap j) 10))))
           (declare (type fixnum lines tail))
           (return (values (the fixnum (+ lines tail)) nil nil)))))

  (defun count-lines-utf8-avx2 (sap size)
    (count-lines-ascii-avx2 sap size))

  (defun count-lines-avx2 (sap size)
    (count-lines-ascii-avx2 sap size)))

#-wc-avx2
(progn
  (defun count-lines-ascii-avx2 (sap size)
    (count-lines-ascii sap size))
  (defun count-lines-utf8-avx2 (sap size)
    (count-lines-utf8 sap size))
  (defun count-lines-avx2 (sap size)
    (count-lines sap size)))


;;; AVX-512 implementation

#+wc-avx512
(progn
  (defun count-lines-512 (sap size)
    (declare (type fixnum size)
             (type sb-sys:system-area-pointer sap)
             (optimize (speed 3) (safety 1)))
    (let ((loop-end (logandc2 size 511))
          (lf-vec +lf-vec+)
          (la0 0) (la1 0) (la2 0) (la3 0))
      (declare (type fixnum loop-end)
               (type avx512bw:u8.64 lf-vec)
               (type (unsigned-byte 62) la0 la1 la2 la3))
      (macrolet ((chunk (offset la)
                   `(incf ,la (popcount64
                               (line-bits-512
                                (avx512bw:u8.64-sap-ref sap (+ i ,offset))
                                lf-vec)))))
        (loop for i of-type fixnum from 0 below loop-end by 512 do
          (chunk 0   la0)
          (chunk 64  la1)
          (chunk 128 la2)
          (chunk 192 la3)
          (chunk 256 la0)
          (chunk 320 la1)
          (chunk 384 la2)
          (chunk 448 la3)))
      (loop with lines of-type (unsigned-byte 64) = (+ la0 la1 la2 la3)
            for j of-type fixnum from loop-end below size
            when (= (sb-sys:sap-ref-8 sap j) 10) do (incf lines)
            finally (return (values (the fixnum lines) nil nil)))))

  (defun count-lines-avx512 (sap size)
    (count-lines-512 sap size))

  (defun count-lines-ascii-avx512 (sap size)
    (count-lines-512 sap size))

  (defun count-lines-utf8-avx512 (sap size)
    (count-lines-512 sap size)))

;;; kernels/lines.cl ends here
