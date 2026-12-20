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
;;; 64-byte chunk.  Bit I of a mask is for byte I in the chunk.  The vector
;;; code is cons-re's, which is built for AVX-512, AVX2 or neither.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defmacro %simd-width ()
  "How many bytes a vector holds in this build: 64, 32, or 0 if there are no
vectors."
  (regex-simd-width 1))

(defmacro %cpu-simd-supported-p ()
  "True at run time when the CPU supports the vector width compiled into this
binary, so a binary built on AVX-512 does not fault on an older CPU."
  (case (regex-simd-width 1)
    (64 `(and (sb-simd-internals:avx512f-supported-p)
              (sb-simd-internals:avx512bw-supported-p)
              t))
    (32 `(and (sb-simd-internals:avx2-supported-p)
              t))
    (t nil)))

(defun simd-available-p ()
  "True if this build has vectors, the CPU supports them, and CUT_NO_SIMD is
not set."
  (let ((off (sb-ext:posix-getenv "CUT_NO_SIMD")))
    (and (plusp (%simd-width))
         (%cpu-simd-supported-p)
         (or (null off) (zerop (length off))))))

(deftype buffer-index ()
  "Non-negative byte offset into a cut buffer, within ARRAY-DIMENSION-LIMIT."
  `(integer 0 ,(1- array-dimension-limit)))

(defmacro %with-loaded-word ((v0 v1 sap base) &body body)
  "Load the 64 bytes at SAP + BASE into vector register(s) V0 (and V1 on AVX2)."
  (case (regex-simd-width 1)
    (64 `(let ((,v0 (%load-8 ,sap ,base)))
           (declare (ignorable ,v0))
           ,@body))
    (32 (let ((s (gensym "SAP"))
              (b (gensym "BASE")))
          `(let* ((,s ,sap)
                  (,b ,base)
                  (,v0 (%load-8 ,s ,b))
                  (,v1 (%load-8 ,s (the buffer-index (+ ,b 32)))))
             (declare (ignorable ,v0 ,v1))
             ,@body)))))

(defmacro %loaded-mask (v0 v1 c)
  "64-bit equality mask for broadcast vector C over already-loaded V0 (and V1)."
  (case (regex-simd-width 1)
    (64 `(%mask-8= ,v0 ,c))
    (32 `(logior (%mask-8= ,v0 ,c)
                 (ash (%mask-8= ,v1 ,c) 32)))))

(defmacro %loaded-nonascii-mask (v0 v1)
  "64-bit mask of bytes >= 128 in already-loaded V0 (and V1 on AVX2)."
  (case (regex-simd-width 1)
    (64 `(%nonascii-mask-8 ,v0))
    (32 `(logior (%nonascii-mask-8 ,v0)
                 (ash (%nonascii-mask-8 ,v1) 32)))))

(declaim (inline %scalar-word-values))
(defun %scalar-word-values (sap from to nl-byte dl-byte)
  "Return (VALUES NL DL) masks for SAP[FROM..TO), at most 64 bytes."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum from to)
           (type (unsigned-byte 8) nl-byte dl-byte))
  ;; The two masks are 64-bit values, so they are boxed in this copy.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with nl of-type (unsigned-byte 64) = 0
        with dl of-type (unsigned-byte 64) = 0
        for i of-type fixnum from from below to
        for bit of-type (integer 0 64) from 0
        for byte = (sb-sys:sap-ref-8 sap i)
        do (when (= byte nl-byte)
             (setf nl (logior nl (ash 1 (the (integer 0 63) bit)))))
           (when (= byte dl-byte)
             (setf dl (logior dl (ash 1 (the (integer 0 63) bit)))))
        finally (return (values nl dl))))

;;; masks.cl ends here
