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
;;; 64-byte chunk.  Bit I of a mask is for byte I in the chunk.  Uses sb-simd
;;; (AVX-512, AVX2) when available and portable 64-bit SWAR on little-endian
;;; hosts.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defun %cpu-tier-supported-p (tier)
  "True at run time when this CPU supports SIMD TIER (:AVX512 or :AVX2)."
  (case tier
    (:avx512 (and #+cut-avx512bw
                  (and (sb-simd-internals:avx512f-supported-p)
                       (sb-simd-internals:avx512bw-supported-p)
                       t)))
    (:avx2 (and #+cut-avx2
                (and (sb-simd-internals:avx2-supported-p)
                     t)))
    (t nil)))

(defvar *cached-simd-tier* :unset)

(defun reset-simd-tier-cache ()
  "Clear the cached runtime SIMD tier (e.g. after changing CUT_SIMD env vars)."
  (setf *cached-simd-tier* :unset))

(pushnew 'reset-simd-tier-cache sb-ext:*init-hooks*)
(pushnew 'reset-simd-tier-cache sb-ext:*save-hooks*)

(defun %detect-simd-tier ()
  (let ((off (sb-ext:posix-getenv "CUT_NO_SIMD"))
        (req (sb-ext:posix-getenv "CUT_SIMD")))
    (cond
      ((and off (plusp (length off)))
       #+cut-swar :swar #-cut-swar nil)
      ((and req (plusp (length req)))
       (cond
         ((or (string-equal req "none") (string-equal req "scalar")) nil)
         ((string-equal req "swar")
          #+cut-swar :swar #-cut-swar nil)
         ((string-equal req "avx2")
          (and (%cpu-tier-supported-p :avx2) :avx2))
         ((string-equal req "avx512")
          (and (%cpu-tier-supported-p :avx512) :avx512))
         (t (error "Unknown CUT_SIMD value: ~a (expected avx512, avx2, swar, scalar, or none)"
                   req))))
      ((%cpu-tier-supported-p :avx512) :avx512)
      ((%cpu-tier-supported-p :avx2) :avx2)
      (t
       #+cut-swar :swar #-cut-swar nil))))

(defun simd-tier ()
  "Return the best runtime SIMD tier (:AVX512, :AVX2, :SWAR, or NIL), cached
until RESET-SIMD-TIER-CACHE or image init/save. Honors CUT_NO_SIMD and
CUT_SIMD (avx512 | avx2 | swar | scalar | none)."
  (let ((cached *cached-simd-tier*))
    (if (eq cached :unset)
        (setf *cached-simd-tier* (%detect-simd-tier))
        cached)))

(defun cons-re-simd-safe-p ()
  "True when cons-re's runtime-tiered literal scanner is safe to execute.
cons-re dispatches across :AVX512, :AVX2, :SWAR, and :SCALAR at run time."
  t)

(deftype buffer-index ()
  "Non-negative byte offset into a cut buffer, within ARRAY-DIMENSION-LIMIT."
  `(integer 0 ,(1- array-dimension-limit)))

(declaim (inline %swar-pack-msb))
(defun %swar-pack-msb (m)
  "Pack bit 7 of each byte lane in 64-bit SWAR mask M into bits 0..7."
  (declare (type (unsigned-byte 64) m)
           (optimize (speed 3) (safety 0)))
  (ash (ldb (byte 64 0) (* (ash m -7) #x0102040810204080)) -56))

(defmacro %broadcast-8/tier (tier byte)
  "Broadcast BYTE across a vector register (or 64-bit splat for :SWAR) for
compile-time SIMD TIER."
  (case tier
    (:avx512
     #+cut-avx512bw
     `(sb-simd-avx512bw:u8.64-broadcast ,byte)
     #-cut-avx512bw
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+cut-avx2
     `(sb-simd-avx2:u8.32-broadcast ,byte)
     #-cut-avx2
     (error "SB-SIMD-AVX2 is not available"))
    (:swar
     `(ldb (byte 64 0) (* (the (unsigned-byte 8) ,byte) #x0101010101010101)))))

(defmacro %with-loaded-word/tier (tier (v0 v1 sap base) &body body)
  "Load the 64 bytes at SAP + BASE into vector register(s) V0 (and V1 on AVX2)
for compile-time SIMD TIER. For :SWAR, bind V0=SAP and V1=BASE."
  (case tier
    (:avx512
     #+cut-avx512bw
     `(let ((,v0 (sb-simd-avx512bw:u8.64-sap-ref ,sap ,base)))
        (declare (ignorable ,v0))
        ,@body)
     #-cut-avx512bw
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+cut-avx2
     (let ((s (gensym "SAP"))
           (b (gensym "BASE")))
       `(let* ((,s ,sap)
               (,b ,base)
               (,v0 (sb-simd-avx2:u8.32-sap-ref ,s ,b))
               (,v1 (sb-simd-avx2:u8.32-sap-ref ,s (the buffer-index (+ ,b 32)))))
          (declare (ignorable ,v0 ,v1))
          ,@body))
     #-cut-avx2
     (error "SB-SIMD-AVX2 is not available"))
    (:swar
     `(let ((,v0 ,sap)
            (,v1 ,base))
        (declare (ignorable ,v0 ,v1))
        ,@body))))

(defmacro %loaded-mask/tier (tier v0 v1 c)
  "64-bit equality mask for broadcast vector/splat C over V0 (and V1) for TIER."
  (case tier
    (:avx512
     #+cut-avx512bw
     `(sb-simd-avx512bw:m8.64-value (sb-simd-avx512bw:u8.64-mask= ,v0 ,c))
     #-cut-avx512bw
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+cut-avx2
     `(logior (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v0 ,c))
              (ash (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v1 ,c)) 32))
     #-cut-avx2
     (error "SB-SIMD-AVX2 is not available"))
    (:swar
     (let ((acc (gensym "ACC"))
           (k (gensym "K"))
           (x (gensym "X"))
           (sub (gensym "SUB"))
           (eqm (gensym "EQ")))
       `(let ((,acc 0))
          (declare (type (unsigned-byte 64) ,acc))
          ,@(loop for off from 0 below 64 by 8
                  for shift = off
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,x (logxor ,k ,c))
                          (,sub (ldb (byte 64 0)
                                     (- (logior ,x #x8080808080808080)
                                        #x0101010101010101)))
                          (,eqm (logandc2 #x8080808080808080 (logior ,sub ,x))))
                     (declare (type (unsigned-byte 64) ,k ,x ,sub ,eqm))
                     (setf ,acc (logior ,acc
                                        (the (unsigned-byte 64)
                                             (ash (%swar-pack-msb ,eqm) ,shift))))))
          ,acc)))))

(defmacro %loaded-two-masks/tier (tier v0 v1 c1 c2)
  "Return (VALUES M1 M2) 64-bit equality masks for C1 and C2 over V0 (and V1).
On :SWAR, each 8-byte word is loaded once."
  (case tier
    (:swar
     (let ((a1 (gensym "A1"))
           (a2 (gensym "A2"))
           (k (gensym "K"))
           (x1 (gensym "X1"))
           (s1 (gensym "S1"))
           (e1 (gensym "E1"))
           (x2 (gensym "X2"))
           (s2 (gensym "S2"))
           (e2 (gensym "E2")))
       `(let ((,a1 0)
              (,a2 0))
          (declare (type (unsigned-byte 64) ,a1 ,a2))
          ,@(loop for off from 0 below 64 by 8
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,x1 (logxor ,k ,c1))
                          (,s1 (ldb (byte 64 0)
                                    (- (logior ,x1 #x8080808080808080)
                                       #x0101010101010101)))
                          (,e1 (logandc2 #x8080808080808080 (logior ,s1 ,x1)))
                          (,x2 (logxor ,k ,c2))
                          (,s2 (ldb (byte 64 0)
                                    (- (logior ,x2 #x8080808080808080)
                                       #x0101010101010101)))
                          (,e2 (logandc2 #x8080808080808080 (logior ,s2 ,x2))))
                     (declare (type (unsigned-byte 64) ,k ,x1 ,s1 ,e1 ,x2 ,s2 ,e2))
                     (setf ,a1 (logior ,a1
                                       (the (unsigned-byte 64)
                                            (ash (%swar-pack-msb ,e1) ,off)))
                           ,a2 (logior ,a2
                                       (the (unsigned-byte 64)
                                            (ash (%swar-pack-msb ,e2) ,off))))))
          (values ,a1 ,a2))))
    (t
     `(values (%loaded-mask/tier ,tier ,v0 ,v1 ,c1)
              (%loaded-mask/tier ,tier ,v0 ,v1 ,c2)))))

(defmacro %loaded-has-nonascii-p/tier (tier v0 v1)
  "True if any byte in V0 (and V1) is >= 128 for TIER. Branchless and
multiply-free on :SWAR."
  (case tier
    (:avx512
     #+cut-avx512bw
     `(not (zerop (sb-simd-avx512bw:m8.64-value
                   (sb-simd-avx512bw:u8.64-mask>=
                    ,v0 (sb-simd-avx512bw:u8.64-broadcast 128)))))
     #-cut-avx512bw
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+cut-avx2
     `(not (zerop (logior (sb-simd-avx2:u8.32-movemask ,v0)
                          (sb-simd-avx2:u8.32-movemask ,v1))))
     #-cut-avx2
     (error "SB-SIMD-AVX2 is not available"))
    (:swar
     `(logtest (logior ,@(loop for off from 0 below 64 by 8
                               collect `(sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off)))))
               #x8080808080808080))))

(defmacro %loaded-nonascii-and-mask/tier (tier v0 v1 c)
  "Return (VALUES HAS-NONASCII-P MASK) for bytes >= 128 and equality mask of C
over V0 (and V1). On :SWAR, each 8-byte word is loaded once with no branches or
multiplies for the non-ASCII test."
  (case tier
    (:swar
     (let ((acc (gensym "ACC"))
           (hi (gensym "HI"))
           (k (gensym "K"))
           (x (gensym "X"))
           (sub (gensym "SUB"))
           (eqm (gensym "EQ")))
       `(let ((,acc 0)
              (,hi 0))
          (declare (type (unsigned-byte 64) ,acc ,hi))
          ,@(loop for off from 0 below 64 by 8
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,x (logxor ,k ,c))
                          (,sub (ldb (byte 64 0)
                                     (- (logior ,x #x8080808080808080)
                                        #x0101010101010101)))
                          (,eqm (logandc2 #x8080808080808080 (logior ,sub ,x))))
                     (declare (type (unsigned-byte 64) ,k ,x ,sub ,eqm))
                     (setf ,hi (logior ,hi ,k)
                           ,acc (logior ,acc
                                        (the (unsigned-byte 64)
                                             (ash (%swar-pack-msb ,eqm) ,off))))))
          (values (logtest ,hi #x8080808080808080) ,acc))))
    (t
     `(values (%loaded-has-nonascii-p/tier ,tier ,v0 ,v1)
              (%loaded-mask/tier ,tier ,v0 ,v1 ,c)))))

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

(defmacro %loaded-ws-masks/tier (tier v0 v1 cn csp ctab utf8-p)
  "Return (VALUES NL WS HAS-NONASCII) for the 64-byte block loaded in V0 (and V1)."
  (case tier
    (:avx512
     #+cut-avx512bw
     `(values (sb-simd-avx512bw:m8.64-value (sb-simd-avx512bw:u8.64-mask= ,v0 ,cn))
              (logior (sb-simd-avx512bw:m8.64-value (sb-simd-avx512bw:u8.64-mask= ,v0 ,csp))
                      (sb-simd-avx512bw:m8.64-value (sb-simd-avx512bw:u8.64-mask= ,v0 ,ctab)))
              (and ,utf8-p
                   (not (zerop (sb-simd-avx512bw:m8.64-value
                                (sb-simd-avx512bw:u8.64-mask>=
                                 ,v0 (sb-simd-avx512bw:u8.64-broadcast 128)))))))
     #-cut-avx512bw
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+cut-avx2
     `(values (logior (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v0 ,cn))
                      (ash (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v1 ,cn)) 32))
              (logior (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v0 ,csp))
                      (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v0 ,ctab))
                      (ash (logior (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v1 ,csp))
                                   (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32= ,v1 ,ctab)))
                           32))
              (and ,utf8-p
                   (not (zerop (logior (sb-simd-avx2:u8.32-movemask ,v0)
                                       (sb-simd-avx2:u8.32-movemask ,v1))))))
     #-cut-avx2
     (error "SB-SIMD-AVX2 is not available"))
    (:swar
     (let ((nl-acc (gensym "NL"))
           (ws-acc (gensym "WS"))
           (hi-acc (gensym "HI"))
           (k (gensym "K"))
           (xn (gensym "XN"))
           (sn (gensym "SN"))
           (en (gensym "EN"))
           (xs (gensym "XS"))
           (ss (gensym "SS"))
           (es (gensym "ES"))
           (xt (gensym "XT"))
           (st (gensym "ST"))
           (et (gensym "ET")))
       `(let ((,nl-acc 0)
              (,ws-acc 0)
              (,hi-acc 0))
          (declare (type (unsigned-byte 64) ,nl-acc ,ws-acc ,hi-acc))
          ,@(loop for off from 0 below 64 by 8
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,xn (logxor ,k ,cn))
                          (,sn (ldb (byte 64 0)
                                    (- (logior ,xn #x8080808080808080) #x0101010101010101)))
                          (,en (logandc2 #x8080808080808080 (logior ,sn ,xn)))
                          (,xs (logxor ,k ,csp))
                          (,ss (ldb (byte 64 0)
                                    (- (logior ,xs #x8080808080808080) #x0101010101010101)))
                          (,es (logandc2 #x8080808080808080 (logior ,ss ,xs)))
                          (,xt (logxor ,k ,ctab))
                          (,st (ldb (byte 64 0)
                                    (- (logior ,xt #x8080808080808080) #x0101010101010101)))
                          (,et (logandc2 #x8080808080808080 (logior ,st ,xt))))
                     (declare (type (unsigned-byte 64) ,k ,xn ,sn ,en ,xs ,ss ,es ,xt ,st ,et))
                     (setf ,hi-acc (logior ,hi-acc ,k)
                           ,nl-acc (logior ,nl-acc
                                           (the (unsigned-byte 64)
                                                (ash (%swar-pack-msb ,en) ,off)))
                           ,ws-acc (logior ,ws-acc
                                           (the (unsigned-byte 64)
                                                (ash (%swar-pack-msb (logior ,es ,et)) ,off))))))
          (values ,nl-acc
                  ,ws-acc
                  (and ,utf8-p (logtest ,hi-acc #x8080808080808080))))))))

(declaim (inline %patch-utf8-blanks %scalar-ws-word-values))
(defun %patch-utf8-blanks (sap base limit ws)
  "OR bit masks for any 3-byte Unicode [:blank:] sequences starting in
SAP[BASE..BASE+64) (with LIMIT >= BASE+66) into WS. Returns (VALUES WS CARRY)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum base limit)
           (type (unsigned-byte 64) ws)
           (ignore limit)
           (optimize (speed 3) (safety 0)))
  (let ((carry 0))
    (declare (type (integer 0 2) carry))
    (loop for off of-type fixnum from 0 below 64 by 8
          for m of-type (unsigned-byte 64)
            = (%swar-e1-e3-mask (sb-sys:sap-ref-64 sap (the fixnum (+ base off))))
          do (loop while (plusp m)
                   do (let* ((lane (ash (the (mod 64) (ftzcnt m)) -3))
                             (bit (the (mod 64) (+ off lane)))
                             (p (the fixnum (+ base bit))))
                        (declare (type (mod 8) lane)
                                 (type (mod 64) bit)
                                 (type fixnum p))
                        (setf m (logand m (1- m)))
                        (when (%utf8-blank-3-p (sb-sys:sap-ref-8 sap p)
                                               (sb-sys:sap-ref-8 sap (1+ p))
                                               (sb-sys:sap-ref-8 sap (+ p 2)))
                          (cond
                            ((<= bit 61)
                             (setf ws (logior ws (the (unsigned-byte 64) (ash 7 bit)))))
                            ((= bit 62)
                             (setf ws (logior ws (the (unsigned-byte 64) (ash 3 62)))
                                   carry 1))
                            (t
                             (setf ws (logior ws (the (unsigned-byte 64) (ash 1 63)))
                                   carry 2)))))))
    (values ws carry)))

(defun %scalar-ws-word-values (sap from to end nl-byte utf8-p carry)
  "Return (VALUES NL WS NEW-CARRY) for SAP[FROM..TO) (<= 64 bytes), checking
3-byte Unicode blanks up to END when UTF8-P is true."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum from to end)
           (type (unsigned-byte 8) nl-byte)
           (type (integer 0 2) carry)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((nl 0)
        (ws 0)
        (len (the fixnum (- to from)))
        (bit 0))
    (declare (type (unsigned-byte 64) nl ws)
             (type (integer 0 64) len bit))
    (loop while (and (plusp carry) (< bit len))
          do (setf ws (logior ws (ash 1 (the (mod 64) bit))))
             (decf carry)
             (incf bit))
    (loop while (< bit len)
          for i of-type fixnum = (+ from bit)
          for b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap i)
          do (cond
               ((= b nl-byte)
                (setf nl (logior nl (ash 1 (the (mod 64) bit))))
                (incf bit))
               ((%blank-p b)
                (setf ws (logior ws (ash 1 (the (mod 64) bit))))
                (incf bit))
               ((and utf8-p (<= #xe1 b #xe3) (<= (+ i 3) end)
                     (%utf8-blank-3-p b
                                      (sb-sys:sap-ref-8 sap (1+ i))
                                      (sb-sys:sap-ref-8 sap (+ i 2))))
                (dotimes (k 3)
                  (if (< bit len)
                      (progn
                        (setf ws (logior ws (ash 1 (the (mod 64) bit))))
                        (incf bit))
                      (incf carry))))
               (t (incf bit))))
    (values nl ws carry)))

;;; masks.cl ends here
