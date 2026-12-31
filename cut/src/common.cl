;;; common.cl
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

;;; Searching and moving bytes, and the buffer that the output is written
;;; from.  Nothing here knows about ranges or fields.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Stock sb-simd has the AVX-512 package but not the mask operations.
  (let ((avx512bw (find-package "SB-SIMD-AVX512BW")))
    (when (and avx512bw (find-symbol "M8.64-VALUE" avx512bw))
      (pushnew :cut-avx512bw *features*)))
  (when (find-package "SB-SIMD-AVX2")
    (pushnew :cut-avx2 *features*))
  (when (eq sb-c:*backend-byte-order* :little-endian)
    (pushnew :cut-swar *features*)))

(declaim (inline %memmove))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memmove" %memmove)
                                 sb-sys:system-area-pointer
    (to sb-sys:system-area-pointer)
    (from sb-sys:system-area-pointer)
    (n sb-alien:unsigned-long)))

(declaim (inline find-byte find-last-byte))
(defun find-byte (sap start end byte)
  "The offset of the first BYTE in SAP[START..END), or -1 if there is none."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (unsigned-byte 8) byte)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (>= start end)
      -1
      (simd-find-u8-sap-forward sap start end byte)))

(defun find-last-byte (sap start end byte)
  "The offset of the last BYTE in SAP[START..END), or -1 if there is none."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (unsigned-byte 8) byte)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (>= start end)
      -1
      (simd-find-u8-sap-backward sap start end byte)))

(defun %realloc-pages (old-sap old-size src-offset kept &key (owned-p t))
  "Compact OLD-SAP[SRC-OFFSET..SRC-OFFSET+KEPT) to offset 0, doubling the page
allocation when KEPT equals OLD-SIZE. Returns (VALUES NEW-SAP NEW-SIZE GREW-P)."
  (declare (type sb-sys:system-area-pointer old-sap)
           (type fixnum old-size src-offset kept)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((grow-p (= kept old-size))
         (new-size (if grow-p (* 2 old-size) old-size))
         (new-sap (if grow-p (alloc-pages new-size) old-sap)))
    (declare (type fixnum new-size))
    (when (and (plusp kept) (or grow-p (plusp src-offset)))
      (%memmove new-sap (sb-sys:sap+ old-sap src-offset) kept))
    (when (and grow-p owned-p)
      (%free old-sap))
    (values new-sap new-size grow-p)))

(defmacro %copy-vec (sap-ref from from-offset to to-offset n width)
  "Copy N >= WIDTH bytes from FROM+FROM-OFFSET to TO+TO-OFFSET using SIMD
SAP-REF loads/stores of WIDTH bytes with an overlapping tail store."
  (let ((f (gensym "FROM"))
        (fo (gensym "FOFF"))
        (tr (gensym "TO"))
        (to-off (gensym "TOFF"))
        (len (gensym "LEN"))
        (tail (gensym "TAIL"))
        (i (gensym "I")))
    `(let ((,f ,from)
           (,fo ,from-offset)
           (,tr ,to)
           (,to-off ,to-offset)
           (,len ,n))
       (declare (type sb-sys:system-area-pointer ,f ,tr)
                (type fixnum ,fo ,to-off ,len))
       (let ((,tail (the fixnum (- ,len ,width))))
         (declare (type fixnum ,tail))
         (loop for ,i of-type fixnum from 0 below ,tail by ,width
               do (setf (,sap-ref ,tr (the fixnum (+ ,to-off ,i)))
                        (,sap-ref ,f (the fixnum (+ ,fo ,i)))))
         (setf (,sap-ref ,tr (the fixnum (+ ,to-off ,tail)))
               (,sap-ref ,f (the fixnum (+ ,fo ,tail))))))))

(defmacro %copy-large-inline/tier (tier from from-offset to to-offset n)
  "Copy N >= 16 non-overlapping bytes without calls for compile-time SIMD TIER
(:AVX512, :AVX2, or NIL)."
  (case tier
    (:avx512
     #+cut-avx512bw
     `(locally (declare (optimize (speed 3) (safety 0)))
        (cond
          ((>= ,n 64)
           (%copy-vec sb-simd-avx512bw:u8.64-sap-ref
                      ,from ,from-offset ,to ,to-offset ,n 64))
          ((>= ,n 32)
           (let ((head (sb-simd-avx2:u8.32-sap-ref ,from ,from-offset))
                 (tail-off (the fixnum (- ,n 32))))
             (setf (sb-simd-avx2:u8.32-sap-ref ,to ,to-offset) head
                   (sb-simd-avx2:u8.32-sap-ref ,to (+ ,to-offset tail-off))
                   (sb-simd-avx2:u8.32-sap-ref ,from
                                               (+ ,from-offset tail-off)))))
          (t
           (let ((head (sb-simd-sse2:u8.16-sap-ref ,from ,from-offset))
                 (tail-off (the fixnum (- ,n 16))))
             (setf (sb-simd-sse2:u8.16-sap-ref ,to ,to-offset) head
                   (sb-simd-sse2:u8.16-sap-ref ,to (+ ,to-offset tail-off))
                   (sb-simd-sse2:u8.16-sap-ref ,from
                                               (+ ,from-offset tail-off)))))))
     #-cut-avx512bw
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+cut-avx2
     `(locally (declare (optimize (speed 3) (safety 0)))
        (cond
          ((>= ,n 32)
           (%copy-vec sb-simd-avx2:u8.32-sap-ref
                      ,from ,from-offset ,to ,to-offset ,n 32))
          (t
           (let ((head (sb-simd-sse2:u8.16-sap-ref ,from ,from-offset))
                 (tail-off (the fixnum (- ,n 16))))
             (setf (sb-simd-sse2:u8.16-sap-ref ,to ,to-offset) head
                   (sb-simd-sse2:u8.16-sap-ref ,to (+ ,to-offset tail-off))
                   (sb-simd-sse2:u8.16-sap-ref ,from
                                               (+ ,from-offset tail-off)))))))
     #-cut-avx2
     (error "SB-SIMD-AVX2 is not available"))
    (t
     `(loop for i of-type fixnum from 0 below (- ,n 8) by 8
            do (setf (sb-sys:sap-ref-64 ,to (+ ,to-offset i))
                     (sb-sys:sap-ref-64 ,from (+ ,from-offset i)))
            finally (setf (sb-sys:sap-ref-64 ,to (+ ,to-offset (- ,n 8)))
                          (sb-sys:sap-ref-64 ,from
                                             (+ ,from-offset (- ,n 8))))))))

(defmacro %copy-inline/tier (tier from from-offset to to-offset n)
  "Copy N bytes without calls using compile-time SIMD TIER."
  (let ((f (gensym "FROM"))
        (fo (gensym "FOFF"))
        (tr (gensym "TO"))
        (to-off (gensym "TOFF"))
        (len (gensym "LEN")))
    `(let ((,f ,from)
           (,fo ,from-offset)
           (,tr ,to)
           (,to-off ,to-offset)
           (,len ,n))
       (declare (type sb-sys:system-area-pointer ,f ,tr)
                (type fixnum ,fo ,to-off ,len))
       (if (>= ,len 16)
           (%copy-large-inline/tier ,tier ,f ,fo ,tr ,to-off ,len)
           (%copy-small ,f ,fo ,tr ,to-off ,len))
       nil)))

(defmacro %put-span-inline/tier (tier out-sap out-fill sap start end)
  "Copy SAP[START..END) to OUT-SAP at OUT-FILL using compile-time SIMD TIER."
  (let ((os (gensym "OSAP"))
        (of (gensym "OFILL"))
        (sp (gensym "SAP"))
        (s (gensym "START"))
        (e (gensym "END"))
        (n (gensym "N")))
    `(let* ((,os ,out-sap)
            (,of ,out-fill)
            (,sp ,sap)
            (,s ,start)
            (,e ,end)
            (,n (the fixnum (- ,e ,s))))
       (declare (type sb-sys:system-area-pointer ,os ,sp)
                (type fixnum ,of ,s ,e ,n))
       (%copy-inline/tier ,tier ,sp ,s ,os ,of ,n)
       (the fixnum (+ ,of ,n)))))

;;; common.cl ends here
