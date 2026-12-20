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

(defmacro %compiled-avx512-p ()
  "True at compile time when SB-SIMD-AVX512BW is present."
  (not (null (find-package "SB-SIMD-AVX512BW"))))

(defmacro %compiled-avx2-p ()
  "True at compile time when SB-SIMD-AVX2 is present."
  (not (null (find-package "SB-SIMD-AVX2"))))

(defmacro %simd-width ()
  "Widest vector width compiled into this build: 64, 32, or 0."
  (cond
    ((find-package "SB-SIMD-AVX512BW") 64)
    ((find-package "SB-SIMD-AVX2") 32)
    (t 0)))

(defun %cpu-tier-supported-p (tier)
  "True at run time when this CPU supports SIMD TIER (:AVX512 or :AVX2)."
  (case tier
    (:avx512 (and (%compiled-avx512-p)
                  (sb-simd-internals:avx512f-supported-p)
                  (sb-simd-internals:avx512bw-supported-p)
                  t))
    (:avx2 (and (%compiled-avx2-p)
                (sb-simd-internals:avx2-supported-p)
                t))
    (t nil)))

(defun simd-tier ()
  "Return the best runtime SIMD tier (:AVX512, :AVX2, or NIL), honoring
CUT_NO_SIMD and CUT_SIMD (avx512 | avx2 | none)."
  (let ((off (sb-ext:posix-getenv "CUT_NO_SIMD"))
        (req (sb-ext:posix-getenv "CUT_SIMD")))
    (cond
      ((and off (plusp (length off))) nil)
      ((and req (plusp (length req)))
       (cond
         ((string-equal req "none") nil)
         ((string-equal req "avx2")
          (and (%cpu-tier-supported-p :avx2) :avx2))
         ((string-equal req "avx512")
          (and (%cpu-tier-supported-p :avx512) :avx512))
         (t (error "Unknown CUT_SIMD value: ~a (expected avx512, avx2, or none)"
                   req))))
      ((%cpu-tier-supported-p :avx512) :avx512)
      ((%cpu-tier-supported-p :avx2) :avx2)
      (t nil))))

(defun cons-re-simd-safe-p ()
  "True when cons-re's compiled literal scanner is safe to execute on the
active SIMD tier."
  (let ((tier (simd-tier)))
    (case (regex-simd-width 1)
      (64 (eq tier :avx512))
      (32 (or (eq tier :avx2) (eq tier :avx512)))
      (t t))))

(defun simd-available-p ()
  "True if a compiled SIMD tier is supported by this CPU and not disabled."
  (not (null (simd-tier))))

(deftype buffer-index ()
  "Non-negative byte offset into a cut buffer, within ARRAY-DIMENSION-LIMIT."
  `(integer 0 ,(1- array-dimension-limit)))

(defmacro %broadcast-8/tier (tier byte)
  "Broadcast BYTE across a vector register for compile-time SIMD TIER."
  (case tier
    (:avx512
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(sb-simd-avx512bw:u8.64-broadcast ,byte)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(sb-simd-avx2:u8.32-broadcast ,byte)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "SB-SIMD-AVX2 is not available"))))

(defmacro %with-loaded-word/tier (tier (v0 v1 sap base) &body body)
  "Load the 64 bytes at SAP + BASE into vector register(s) V0 (and V1 on AVX2)
for compile-time SIMD TIER."
  (case tier
    (:avx512
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(let ((,v0 (sb-simd-avx512bw:u8.64-sap-ref ,sap ,base)))
        (declare (ignorable ,v0))
        ,@body)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (let ((s (gensym "SAP"))
           (b (gensym "BASE")))
       `(let* ((,s ,sap)
               (,b ,base)
               (,v0 (sb-simd-avx2:u8.32-sap-ref ,s ,b))
               (,v1 (sb-simd-avx2:u8.32-sap-ref ,s (the buffer-index (+ ,b 32)))))
          (declare (ignorable ,v0 ,v1))
          ,@body))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "SB-SIMD-AVX2 is not available"))))

(defmacro %loaded-mask/tier (tier v0 v1 c)
  "64-bit equality mask for broadcast vector C over V0 (and V1) for TIER."
  (case tier
    (:avx512
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(sb-simd-avx512bw:m8.64-value (sb-simd-avx512bw:u8.64-mask= ,v0 ,c))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(logior (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v0 ,c))
              (ash (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v1 ,c)) 32))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "SB-SIMD-AVX2 is not available"))))

(defmacro %loaded-nonascii-mask/tier (tier v0 v1)
  "64-bit mask of bytes >= 128 in V0 (and V1) for TIER."
  (case tier
    (:avx512
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(sb-simd-avx512bw:m8.64-value
       (sb-simd-avx512bw:u8.64-mask>= ,v0 (sb-simd-avx512bw:u8.64-broadcast 128)))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(logior (sb-simd-avx2:u8.32-movemask ,v0)
              (ash (sb-simd-avx2:u8.32-movemask ,v1) 32))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "SB-SIMD-AVX2 is not available"))))

(defmacro %with-loaded-word ((v0 v1 sap base) &body body)
  "Load the 64 bytes at SAP + BASE into vector register(s) V0 (and V1 on AVX2)."
  (case (regex-simd-width 1)
    (64 `(%with-loaded-word/tier :avx512 (,v0 ,v1 ,sap ,base) ,@body))
    (32 `(%with-loaded-word/tier :avx2 (,v0 ,v1 ,sap ,base) ,@body))))

(defmacro %loaded-mask (v0 v1 c)
  "64-bit equality mask for broadcast vector C over already-loaded V0 (and V1)."
  (case (regex-simd-width 1)
    (64 `(%loaded-mask/tier :avx512 ,v0 ,v1 ,c))
    (32 `(%loaded-mask/tier :avx2 ,v0 ,v1 ,c))))

(defmacro %loaded-nonascii-mask (v0 v1)
  "64-bit mask of bytes >= 128 in already-loaded V0 (and V1 on AVX2)."
  (case (regex-simd-width 1)
    (64 `(%loaded-nonascii-mask/tier :avx512 ,v0 ,v1))
    (32 `(%loaded-nonascii-mask/tier :avx2 ,v0 ,v1))))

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
