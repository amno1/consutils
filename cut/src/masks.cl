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

;;; Bit masks of where the line delimiters and the field delimiters are in a
;;; block of bytes: bit I of word W is for the byte 64 * W + I.  The vectors
;;; are those of cons-re, which is built for AVX-512, AVX2 or neither.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defmacro %simd-width ()
  "The bytes in a vector of this build: 64, 32, or 0 for none."
  (regex-simd-width 1))

(defun simd-available-p ()
  "True if this build has vectors and CUT_NO_SIMD does not turn them off."
  (let ((off (sb-ext:posix-getenv "CUT_NO_SIMD")))
    (and (plusp (%simd-width))
         (or (null off) (zerop (length off))))))

(declaim (inline %scalar-word))
(defun %scalar-word (sap from to nl-byte dl-byte nl-bits dl-bits word)
  "Set the masks of the bytes SAP[FROM..TO), at most 64 of them, as the word
WORD of NL-BITS for the line delimiter NL-BYTE and of DL-BITS for the field
delimiter DL-BYTE."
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
  "The code that sets the masks of the whole words of the first FULL words, a
vector or two at a time.  There is none for a build without vectors."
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
  "Set the words of NL-BITS for the bytes that are NL-BYTE in the N bytes at
SAP, and those of DL-BITS for the ones that are DL-BYTE.  The bits of the
last word past the N bytes are zero."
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
