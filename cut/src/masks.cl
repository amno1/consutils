;;; masks.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Bit masks for where the line delimiters and the field delimiters are in a
;;; block of bytes.  Bit I of word W is for byte 64 * W + I.  The vector code
;;; is cons-re's, which is built for AVX-512, AVX2 or neither.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defmacro %simd-width ()
  "How many bytes a vector holds in this build: 64, 32, or 0 if there are no
vectors."
  (regex-simd-width 1))

(defun simd-available-p ()
  "True if this build has vectors and CUT_NO_SIMD is not set."
  (let ((off (sb-ext:posix-getenv "CUT_NO_SIMD")))
    (and (plusp (%simd-width))
         (or (null off) (zerop (length off))))))

(declaim (inline %scalar-word))
(defun %scalar-word (sap from to nl-byte dl-byte nl-bits dl-bits word)
  "Set word WORD of NL-BITS and DL-BITS from the bytes SAP[FROM..TO), at most 64
of them. A bit is set where the byte is NL-BYTE, the line delimiter, or DL-BYTE,
the field delimiter."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum from to word)
           (type (unsigned-byte 8) nl-byte dl-byte)
           (type (simple-array (unsigned-byte 64) (*)) nl-bits dl-bits))
  (loop with nl of-type (unsigned-byte 64) = 0
        with dl of-type (unsigned-byte 64) = 0
        for i of-type fixnum from from below to
        for bit of-type (integer 0 63) from 0
        for byte = (sb-sys:sap-ref-8 sap i)
        do (when (= byte nl-byte)
             (setf nl (logior nl (ash 1 bit))))
           (when (= byte dl-byte)
             (setf dl (logior dl (ash 1 bit))))
        finally (setf (aref nl-bits word) nl
                      (aref dl-bits word) dl)))

(defmacro %vector-words ()
  "Code that sets the first FULL words of the masks with vectors. It does
nothing in a build without vectors."
  (case (regex-simd-width 1)
    (64 `(let ((cn (%broadcast-8 nl-byte))
               (cd (%broadcast-8 dl-byte)))
           (loop for word of-type fixnum from 0 below full
                 for v = (%load-8 sap (ash word 6))
                 do (setf (aref nl-bits word) (%mask-8= v cn)
                          (aref dl-bits word) (%mask-8= v cd)))))
    (32 `(let ((cn (%broadcast-8 nl-byte))
               (cd (%broadcast-8 dl-byte)))
           (loop for word of-type fixnum from 0 below full
                 for i of-type fixnum = (ash word 6)
                 for v0 = (%load-8 sap i)
                 for v1 = (%load-8 sap (+ i 32))
                 do (setf (aref nl-bits word)
                          (logior (%mask-8= v0 cn)
                                  (ash (%mask-8= v1 cn) 32))
                          (aref dl-bits word)
                          (logior (%mask-8= v0 cd)
                                  (ash (%mask-8= v1 cd) 32))))))))

(defun fill-masks (sap n nl-byte dl-byte nl-bits dl-bits)
  "Fill NL-BITS with a bit for each of the N bytes at SAP that is NL-BYTE, and
DL-BITS with one for each that is DL-BYTE. Bit I of word W is for byte 64 * W +
I. Bits past byte N are zero."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum n)
           (type (unsigned-byte 8) nl-byte dl-byte)
           (type (simple-array (unsigned-byte 64) (*)) nl-bits dl-bits))
  (let ((full (ash n -6)))
    (declare (type fixnum full))
    (%vector-words)
    (loop for word of-type fixnum from (if (plusp (%simd-width)) full 0)
            below (ceiling n 64)
          for from of-type fixnum = (ash word 6)
          do (%scalar-word sap from (min n (+ from 64)) nl-byte dl-byte
                           nl-bits dl-bits word))))

;;; masks.cl ends here
