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

(deftype buffer-index ()
  "Non-negative byte offset into a cut buffer, within ARRAY-DIMENSION-LIMIT."
  `(integer 0 ,(1- array-dimension-limit)))

(declaim (inline %swar-pack-msb))
(defun %swar-pack-msb (m)
  "Pack bit 7 of each byte lane in 64-bit SWAR mask M into bits 0..7."
  (declare (type (unsigned-byte 64) m)
           (optimize (speed 3) (safety 0)))
  (ash (ldb (byte 64 0) (* (ash m -7) #x0102040810204080)) -56))

(defmacro %swar-eq-splat (word splat)
  "Set bit 7 of each byte lane in 64-bit WORD equal to the broadcast byte in SPLAT."
  (let ((x (gensym "X"))
        (sub (gensym "SUB")))
    `(let* ((,x (logxor ,word ,splat))
            (,sub (ldb (byte 64 0)
                       (- (logior ,x #x8080808080808080)
                          #x0101010101010101))))
       (declare (type (unsigned-byte 64) ,x ,sub))
       (logandc2 #x8080808080808080 (logior ,sub ,x)))))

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
           (eqm (gensym "EQ")))
       `(let ((,acc 0))
          (declare (type (unsigned-byte 64) ,acc))
          ,@(loop for off from 0 below 64 by 8
                  for shift = off
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,eqm (%swar-eq-splat ,k ,c)))
                     (declare (type (unsigned-byte 64) ,k ,eqm))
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
           (e1 (gensym "E1"))
           (e2 (gensym "E2")))
       `(let ((,a1 0)
              (,a2 0))
          (declare (type (unsigned-byte 64) ,a1 ,a2))
          ,@(loop for off from 0 below 64 by 8
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,e1 (%swar-eq-splat ,k ,c1))
                          (,e2 (%swar-eq-splat ,k ,c2)))
                     (declare (type (unsigned-byte 64) ,k ,e1 ,e2))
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
           (eqm (gensym "EQ")))
       `(let ((,acc 0)
              (,hi 0))
          (declare (type (unsigned-byte 64) ,acc ,hi))
          ,@(loop for off from 0 below 64 by 8
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,eqm (%swar-eq-splat ,k ,c)))
                     (declare (type (unsigned-byte 64) ,k ,eqm))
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
           (en (gensym "EN"))
           (es (gensym "ES"))
           (et (gensym "ET")))
       `(let ((,nl-acc 0)
              (,ws-acc 0)
              (,hi-acc 0))
          (declare (type (unsigned-byte 64) ,nl-acc ,ws-acc ,hi-acc))
          ,@(loop for off from 0 below 64 by 8
                  collect
                  `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                          (,en (%swar-eq-splat ,k ,cn))
                          (,es (%swar-eq-splat ,k ,csp))
                          (,et (%swar-eq-splat ,k ,ctab)))
                     (declare (type (unsigned-byte 64) ,k ,en ,es ,et))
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

(defmacro %loaded-ge-mask/tier (tier v0 v1 threshold)
  "64-bit mask of bytes >= THRESHOLD (compile-time constant in 128..255) in V0/V1."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((thr (the (integer 128 255) threshold)))
    (case tier
      (:avx512
       #+cut-avx512bw
       `(sb-simd-avx512bw:m8.64-value
         (sb-simd-avx512bw:u8.64-mask>= ,v0 (sb-simd-avx512bw:u8.64-broadcast ,thr)))
       #-cut-avx512bw
       (error "SB-SIMD-AVX512BW is not available"))
      (:avx2
       #+cut-avx2
       (if (= thr 128)
           `(logior (sb-simd-avx2:u8.32-movemask ,v0)
                    (ash (sb-simd-avx2:u8.32-movemask ,v1) 32))
           `(let ((c (sb-simd-avx2:u8.32-broadcast ,thr)))
              (logior (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32>= ,v0 c))
                      (ash (sb-simd-avx2:u8.32-movemask (sb-simd-avx2:u8.32>= ,v1 c)) 32))))
       #-cut-avx2
       (error "SB-SIMD-AVX2 is not available"))
      (:swar
       (let ((acc (gensym "ACC"))
             (k (gensym "K"))
             (m (gensym "M"))
             (add-const (* (- 256 thr) #x0101010101010101)))
         `(let ((,acc 0))
            (declare (type (unsigned-byte 64) ,acc))
            ,@(loop for off from 0 below 64 by 8
                    collect
                    `(let* ((,k (sb-sys:sap-ref-64 ,v0 (the fixnum (+ ,v1 ,off))))
                            (,m ,(if (= thr 128)
                                     `(logand ,k #x8080808080808080)
                                     `(logand ,k
                                              (ldb (byte 64 0)
                                                   (+ (logand ,k #x7f7f7f7f7f7f7f7f)
                                                      ,add-const))
                                              #x8080808080808080))))
                       (declare (type (unsigned-byte 64) ,k ,m))
                       (setf ,acc (logior ,acc
                                          (the (unsigned-byte 64)
                                               (ash (%swar-pack-msb ,m) ,off))))))
            ,acc))))))

(defmacro %validate-utf8-block-swar (sap base cn)
  "Single-pass 64-byte SWAR UTF-8 validator. Returns (VALUES VALID-P NL CS NBYTES ASCII-P)."
  (let ((has-hi (gensym "HI")) (nl-raw (gensym "NL"))
        (m-cont (gensym "MC")) (m-c2 (gensym "C2"))
        (m-e0 (gensym "E0")) (m-f0 (gensym "F0"))
        (bad (gensym "BAD")) (sp3 (gensym "SP3")) (sp4 (gensym "SP4"))
        (k (gensym "K")) (hi (gensym "H")) (lo (gensym "L"))
        (c0 (gensym "W0")) (c2 (gensym "W2")) (e0 (gensym "WE0"))
        (e1 (gensym "WE1")) (f0 (gensym "WF0")) (f1 (gensym "WF1"))
        (f4 (gensym "WF4")) (f5 (gensym "WF5"))
        (ed (gensym "ED")) (cnt (gensym "CNT")))
    `(multiple-value-bind (,has-hi ,nl-raw)
         (%loaded-nonascii-and-mask/tier :swar ,sap ,base ,cn)
       (declare (type (unsigned-byte 64) ,nl-raw))
       (if (not ,has-hi)
           (values t ,nl-raw (logxor ,nl-raw #xffffffffffffffff) 64 t)
           (let ((,m-cont 0) (,m-c2 0) (,m-e0 0) (,m-f0 0)
                 (,bad 0) (,sp3 0) (,sp4 0))
             (declare (type (unsigned-byte 64) ,m-cont ,m-c2 ,m-e0 ,m-f0 ,bad ,sp3 ,sp4))
             ,@(loop for off from 0 below 64 by 8
                     collect
                     `(let* ((,k (sb-sys:sap-ref-64 ,sap (the fixnum (+ ,base ,off))))
                             (,hi (logand ,k #x8080808080808080))
                             (,lo (logand ,k #x7f7f7f7f7f7f7f7f))
                             (,c0 (logand ,hi (ldb (byte 64 0) (+ ,lo #x4040404040404040))))
                             (,c2 (logand ,hi (ldb (byte 64 0) (+ ,lo #x3e3e3e3e3e3e3e3e))))
                             (,e0 (logand ,hi (ldb (byte 64 0) (+ ,lo #x2020202020202020))))
                             (,f0 (logand ,hi (ldb (byte 64 0) (+ ,lo #x1010101010101010))))
                             (,f5 (logand ,hi (ldb (byte 64 0) (+ ,lo #x0b0b0b0b0b0b0b0b))))
                             (,cnt (logxor ,hi ,c0)))
                        (declare (type (unsigned-byte 64) ,k ,hi ,lo ,c0 ,c2 ,e0 ,f0 ,f5 ,cnt))
                        (setf ,bad (logior ,bad (logxor ,c0 ,c2) ,f5)
                              ,m-cont (logior ,m-cont (the (unsigned-byte 64)
                                                           (ash (%swar-pack-msb ,cnt) ,off)))
                              ,m-c2 (logior ,m-c2 (the (unsigned-byte 64)
                                                       (ash (%swar-pack-msb ,c2) ,off))))
                        (unless (zerop ,e0)
                          (let* ((,e1 (logand ,hi (ldb (byte 64 0) (+ ,lo #x1f1f1f1f1f1f1f1f))))
                                 (,ed (%swar-eq-splat ,k #xedededededededed)))
                            (declare (type (unsigned-byte 64) ,e1 ,ed))
                            (setf ,sp3 (logior ,sp3 (logxor ,e0 ,e1) ,ed)
                                  ,m-e0 (logior ,m-e0 (the (unsigned-byte 64)
                                                           (ash (%swar-pack-msb ,e0) ,off))))))
                        (unless (zerop ,f0)
                          (let ((,f1 (logand ,hi (ldb (byte 64 0) (+ ,lo #x0f0f0f0f0f0f0f0f))))
                                (,f4 (logand ,hi (ldb (byte 64 0) (+ ,lo #x0c0c0c0c0c0c0c0c)))))
                            (declare (type (unsigned-byte 64) ,f1 ,f4))
                            (setf ,sp4 (logior ,sp4 (logxor ,f0 ,f1) ,f4)
                                  ,m-f0 (logior ,m-f0 (the (unsigned-byte 64)
                                                           (ash (%swar-pack-msb ,f0) ,off))))))))
             (cond
               ((not (zerop ,bad))
                (values nil 0 0 0 nil))
               ((zerop ,m-e0)
                (let* ((trim-p (logbitp 63 ,m-c2))
                       (nbytes (if trim-p 63 64))
                       (valid-mask (if trim-p #x7fffffffffffffff #xffffffffffffffff))
                       (l2 (logand ,m-c2 valid-mask))
                       (mc (logand ,m-cont valid-mask)))
                  (declare (type (integer 61 64) nbytes)
                           (type (unsigned-byte 64) valid-mask l2 mc))
                  (if (= (ldb (byte 64 0) (ash l2 1)) mc)
                      (let ((nl (logand ,nl-raw valid-mask)))
                        (declare (type (unsigned-byte 64) nl))
                        (values t nl (logandc2 valid-mask (logior mc nl)) nbytes nil))
                      (values nil 0 0 0 nil))))
               (t
                (let* ((lead2 (logxor ,m-c2 ,m-e0))
                       (lead3 (logxor ,m-e0 ,m-f0))
                       (lead4 ,m-f0)
                       (nbytes (cond
                                 ((logbitp 61 lead4) 61)
                                 ((logbitp 62 (logior lead3 lead4)) 62)
                                 ((logbitp 63 ,m-c2) 63)
                                 (t 64)))
                       (valid-mask (if (= nbytes 64)
                                       #xffffffffffffffff
                                       (1- (the (unsigned-byte 64) (ash 1 nbytes)))))
                       (l2 (logand lead2 valid-mask))
                       (l3 (logand lead3 valid-mask))
                       (l4 (logand lead4 valid-mask))
                       (mc (logand ,m-cont valid-mask))
                       (exp (logior (ldb (byte 64 0) (ash (logior l2 l3 l4) 1))
                                    (ldb (byte 64 0) (ash (logior l3 l4) 2))
                                    (ldb (byte 64 0) (ash l4 3))))
                       (ok (= exp mc)))
                  (declare (type (unsigned-byte 64)
                                 lead2 lead3 lead4 valid-mask l2 l3 l4 mc exp)
                           (type (integer 61 64) nbytes))
                  (when (and ok (not (zerop ,sp3)))
                    (let* ((m-e0-eq (logand l3 (%loaded-mask/tier :swar ,sap ,base #xe0e0e0e0e0e0e0e0)))
                           (m-ed-eq (logand l3 (%loaded-mask/tier :swar ,sap ,base #xedededededededed))))
                      (declare (type (unsigned-byte 64) m-e0-eq m-ed-eq))
                      (unless (zerop (logior m-e0-eq m-ed-eq))
                        (let ((m-a0 (%loaded-ge-mask/tier :swar ,sap ,base #xA0)))
                          (declare (type (unsigned-byte 64) m-a0))
                          (when (or (logtest (ldb (byte 64 0) (ash m-e0-eq 1))
                                             (logxor m-a0 #xffffffffffffffff))
                                    (logtest (ldb (byte 64 0) (ash m-ed-eq 1)) m-a0))
                            (setf ok nil))))))
                  (when (and ok (not (zerop ,sp4)))
                    (let* ((m-f0-eq (logand l4 (%loaded-mask/tier :swar ,sap ,base #xf0f0f0f0f0f0f0f0)))
                           (m-f4-eq (logand l4 (%loaded-mask/tier :swar ,sap ,base #xf4f4f4f4f4f4f4f4))))
                      (declare (type (unsigned-byte 64) m-f0-eq m-f4-eq))
                      (unless (zerop (logior m-f0-eq m-f4-eq))
                        (let ((m-90 (%loaded-ge-mask/tier :swar ,sap ,base #x90)))
                          (declare (type (unsigned-byte 64) m-90))
                          (when (or (logtest (ldb (byte 64 0) (ash m-f0-eq 1))
                                             (logxor m-90 #xffffffffffffffff))
                                    (logtest (ldb (byte 64 0) (ash m-f4-eq 1)) m-90))
                            (setf ok nil))))))
                  (if ok
                      (let ((nl (logand ,nl-raw valid-mask)))
                        (declare (type (unsigned-byte 64) nl))
                        (values t nl (logandc2 valid-mask (logior mc nl)) nbytes nil))
                      (values nil 0 0 0 nil))))))))))

(defmacro %validate-utf8-block/tier (tier v0 v1 cn)
  "Validate 64 bytes in V0/V1 starting at a character boundary, trimming any
incomplete trailing multi-byte lead. Returns (VALUES VALID-P NL CS NBYTES ASCII-P)."
  (if (eq tier :swar)
      `(%validate-utf8-block-swar ,v0 ,v1 ,cn)
      `(let ((nl-raw (%loaded-mask/tier ,tier ,v0 ,v1 ,cn))
             (m-hi (%loaded-ge-mask/tier ,tier ,v0 ,v1 #x80)))
         (declare (type (unsigned-byte 64) nl-raw m-hi))
         (if (zerop m-hi)
             (values t nl-raw (logxor nl-raw #xffffffffffffffff) 64 t)
             (let* ((m-c0 (%loaded-ge-mask/tier ,tier ,v0 ,v1 #xC0))
                    (m-c2 (%loaded-ge-mask/tier ,tier ,v0 ,v1 #xC2))
                    (m-e0 (%loaded-ge-mask/tier ,tier ,v0 ,v1 #xE0))
                    (m-cont (logxor m-hi m-c0)))
               (declare (type (unsigned-byte 64) m-c0 m-c2 m-e0 m-cont))
               (cond
                 ((/= m-c0 m-c2)
                  (values nil 0 0 0 nil))
                 ((zerop m-e0)
                  (let* ((trim-p (logbitp 63 m-c2))
                         (nbytes (if trim-p 63 64))
                         (valid-mask (if trim-p #x7fffffffffffffff #xffffffffffffffff))
                         (l2 (logand m-c2 valid-mask))
                         (mc (logand m-cont valid-mask))
                         (exp (ldb (byte 64 0) (ash l2 1))))
                    (declare (type (integer 61 64) nbytes)
                             (type (unsigned-byte 64) valid-mask l2 mc exp))
                    (if (= exp mc)
                        (let ((nl (logand nl-raw valid-mask)))
                          (declare (type (unsigned-byte 64) nl))
                          (values t nl (logandc2 valid-mask (logior mc nl)) nbytes nil))
                        (values nil 0 0 0 nil))))
                 (t
                  (let* ((m-f0 (%loaded-ge-mask/tier ,tier ,v0 ,v1 #xF0))
                         (m-f5 (if (zerop m-f0)
                                   0
                                   (%loaded-ge-mask/tier ,tier ,v0 ,v1 #xF5))))
                    (declare (type (unsigned-byte 64) m-f0 m-f5))
                    (if (not (zerop m-f5))
                        (values nil 0 0 0 nil)
                        (let* ((lead2 (logxor m-c2 m-e0))
                               (lead3 (logxor m-e0 m-f0))
                               (lead4 m-f0)
                               (nbytes (cond
                                         ((logbitp 61 lead4) 61)
                                         ((logbitp 62 (logior lead3 lead4)) 62)
                                         ((logbitp 63 m-c2) 63)
                                         (t 64)))
                               (valid-mask (if (= nbytes 64)
                                               #xffffffffffffffff
                                               (1- (the (unsigned-byte 64)
                                                        (ash 1 nbytes)))))
                               (l2 (logand lead2 valid-mask))
                               (l3 (logand lead3 valid-mask))
                               (l4 (logand lead4 valid-mask))
                               (mc (logand m-cont valid-mask))
                               (exp (logior (ldb (byte 64 0) (ash (logior l2 l3 l4) 1))
                                            (ldb (byte 64 0) (ash (logior l3 l4) 2))
                                            (ldb (byte 64 0) (ash l4 3))))
                               (ok (= exp mc)))
                          (declare (type (unsigned-byte 64)
                                         lead2 lead3 lead4 valid-mask l2 l3 l4 mc exp)
                                   (type (integer 61 64) nbytes))
                          (when (and ok (not (zerop l3)))
                            (let* ((m-e0-eq (logand l3 (%loaded-mask/tier
                                                        ,tier ,v0 ,v1
                                                        (%broadcast-8/tier ,tier #xE0))))
                                   (m-ed-eq (logand l3 (%loaded-mask/tier
                                                        ,tier ,v0 ,v1
                                                        (%broadcast-8/tier ,tier #xED)))))
                              (declare (type (unsigned-byte 64) m-e0-eq m-ed-eq))
                              (unless (zerop (logior m-e0-eq m-ed-eq))
                                (let ((m-a0 (%loaded-ge-mask/tier ,tier ,v0 ,v1 #xA0)))
                                  (declare (type (unsigned-byte 64) m-a0))
                                  (when (or (logtest (ldb (byte 64 0) (ash m-e0-eq 1))
                                                     (logxor m-a0 #xffffffffffffffff))
                                            (logtest (ldb (byte 64 0) (ash m-ed-eq 1)) m-a0))
                                    (setf ok nil))))))
                          (when (and ok (not (zerop l4)))
                            (let* ((m-f0-eq (logand l4 (%loaded-mask/tier
                                                        ,tier ,v0 ,v1
                                                        (%broadcast-8/tier ,tier #xF0))))
                                   (m-f4-eq (logand l4 (%loaded-mask/tier
                                                        ,tier ,v0 ,v1
                                                        (%broadcast-8/tier ,tier #xF4)))))
                              (declare (type (unsigned-byte 64) m-f0-eq m-f4-eq))
                              (unless (zerop (logior m-f0-eq m-f4-eq))
                                (let ((m-90 (%loaded-ge-mask/tier ,tier ,v0 ,v1 #x90)))
                                  (declare (type (unsigned-byte 64) m-90))
                                  (when (or (logtest (ldb (byte 64 0) (ash m-f0-eq 1))
                                                     (logxor m-90 #xffffffffffffffff))
                                            (logtest (ldb (byte 64 0) (ash m-f4-eq 1)) m-90))
                                    (setf ok nil))))))
                          (if ok
                              (let ((nl (logand nl-raw valid-mask)))
                                (declare (type (unsigned-byte 64) nl))
                                (values t nl (logandc2 valid-mask (logior mc nl)) nbytes nil))
                              (values nil 0 0 0 nil))))))))))))

(defun %scalar-utf8-char-starts-and-nl (sap base limit end nl-byte)
  "Build (VALUES NL CS NBYTES) for SAP[BASE..LIMIT) (<= 64 bytes) starting at a
character boundary, decoding UTF-8 against END so valid sequences crossing LIMIT
are deferred to the next slice while invalid bytes count as 1-byte characters."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum base limit end)
           (type (unsigned-byte 8) nl-byte)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((nl 0)
        (cs 0)
        (i base))
    (declare (type (unsigned-byte 64) nl cs)
             (type fixnum i))
    (loop while (< i limit)
          for bit of-type (mod 64) = (the (mod 64) (- i base))
          for b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap i)
          do (cond
               ((= b nl-byte)
                (setf nl (logior nl (the (unsigned-byte 64) (ash 1 bit))))
                (incf i))
               ((< b 128)
                (setf cs (logior cs (the (unsigned-byte 64) (ash 1 bit))))
                (incf i))
               (t
                (multiple-value-bind (cp next) (utf8-decode-sap sap i end)
                  (declare (ignore cp)
                           (type fixnum next))
                  (when (and (> next limit) (> i base))
                    (return))
                  (setf cs (logior cs (the (unsigned-byte 64) (ash 1 bit)))
                        i next)))))
    (values nl cs (the (integer 1 64) (- i base)))))

;;; masks.cl ends here
