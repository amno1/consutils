;;; kernels/common.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Shared SIMD and SWAR kernel helpers for AVX2, AVX-512, and Generic backends.

#-sbcl
(error "This file requires SBCL compiler.")

(in-package :wordcount.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Generic SWAR helpers

(defmacro latch-first-event! (ws-bits vis-bits any-event starts-with-vis)
  (let ((ws (gensym "WS"))
        (vis (gensym "VIS"))
        (ev (gensym "EV")))
    `(when (zerop ,any-event)
       (let* ((,ws ,ws-bits)
              (,vis ,vis-bits)
              (,ev (logior ,ws ,vis)))
         (declare (type (unsigned-byte 64) ,ws ,vis ,ev))
         (unless (zerop ,ev)
           (setf ,starts-with-vis (if (logbitp (ftzcnt ,ev) ,vis) 1 0)
                 ,any-event 1))))))

(defmacro ascii-word-step! (byte words prev-in-word any-event starts-with-vis)
  (let ((b (gensym "B"))
        (ws-p (gensym "WS-P"))
        (vis-p (gensym "VIS-P")))
    `(let* ((,b ,byte)
            (,ws-p (or (= ,b 32) (<= 9 ,b 13)))
            (,vis-p (<= 33 ,b 126)))
       (cond (,ws-p
              (when (zerop ,any-event)
                (setf ,starts-with-vis 0
                      ,any-event 1))
              (setf ,prev-in-word 0))
             (,vis-p
              (when (zerop ,any-event)
                (setf ,starts-with-vis 1
                      ,any-event 1))
              (when (zerop ,prev-in-word)
                (incf ,words))
              (setf ,prev-in-word 1))))))

(declaim (inline utf8-step-byte)
         (ftype (function ((unsigned-byte 8) (unsigned-byte 10))
                          (values (integer 0 4) (unsigned-byte 10) &optional))
                utf8-step-byte))
(defun utf8-step-byte (byte utf8-state)
  "Advance exact RFC 3629 DFA state on scalar BYTE.
Returns (VALUES END-LEN NEXT-STATE) where END-LEN is 0 (non-terminal / invalid)
or 1..4 (valid completed character length)."
  (declare (type (unsigned-byte 8) byte)
           (type (unsigned-byte 10) utf8-state)
           (optimize (speed 3) (safety 1)))
  (cond
    ((<= byte #x7F) (values 1 0))
    ((<= byte #xBF)
     (cond
       ((logbitp 0 utf8-state) (values 2 0))
       ((logbitp 4 utf8-state) (values 3 0))
       ((logbitp 9 utf8-state) (values 4 0))
       ((logbitp 2 utf8-state)
        (if (>= byte #xA0) (values 0 #.(ash 1 4)) (values 0 0)))
       ((logbitp 3 utf8-state)
        (if (<= byte #x9F) (values 0 #.(ash 1 4)) (values 0 0)))
       ((logbitp 1 utf8-state)
        (values 0 #.(ash 1 4)))
       ((logbitp 6 utf8-state)
        (if (>= byte #x90) (values 0 #.(ash 1 8)) (values 0 0)))
       ((logbitp 7 utf8-state)
        (if (<= byte #x8F) (values 0 #.(ash 1 8)) (values 0 0)))
       ((logbitp 5 utf8-state)
        (values 0 #.(ash 1 8)))
       ((logbitp 8 utf8-state)
        (values 0 #.(ash 1 9)))
       (t (values 0 0))))
    ((<= byte #xC1) (values 0 0))
    ((<= byte #xDF) (values 0 #b0000000001))
    ((= byte #xE0)  (values 0 #b0000000110))
    ((= byte #xED)  (values 0 #b0000001010))
    ((<= byte #xEF) (values 0 #b0000000010))
    ((= byte #xF0)  (values 0 #b0001100000))
    ((= byte #xF4)  (values 0 #b0010100000))
    ((<= byte #xF3) (values 0 #b0000100000))
    (t (values 0 0))))

(defmacro gen-swar-kernel
    (sap size clines cwords cchars utf8
     &optional (init-in-word 0) (init-utf8-state 0))
  (let* ((strict-p (and utf8 (or (eq utf8 'strict)
                                 (and (consp utf8)
                                      (or (eq (car utf8) 'quote)
                                          (eq (car utf8) 'function))
                                      (eq (cadr utf8) 'strict)))))
         (loop-end (gensym "LOOP-END"))
         (i (gensym "I"))
         (c (gensym "C"))
         (j (gensym "J"))
         (b (gensym "B"))
         (prev-in-word (gensym "PREV-IN-WORD"))
         (any-event (gensym "ANY-EVENT"))
         (starts-with-vis (gensym "STARTS-WITH-VIS"))
         (utf8-state (gensym "UTF8-STATE")))
    `(let* ((,loop-end (logandc2 ,size 7))
            ,@(when clines `((lines 0)))
            ,@(when cwords `((words 0)))
            ,@(when cchars `((chars ,(if (not utf8) size 0))))
            (,prev-in-word (logand ,init-in-word 1))
            (,any-event 0)
            (,starts-with-vis 0)
            (,utf8-state (logand ,init-utf8-state #x3FF)))
       (declare (type fixnum ,loop-end
                      ,@(when clines `(lines))
                      ,@(when cwords `(words))
                      ,@(when cchars `(chars)))
                (type bit ,prev-in-word ,any-event ,starts-with-vis)
                (type (unsigned-byte 10) ,utf8-state)
                (ignorable ,prev-in-word ,any-event ,starts-with-vis
                           ,utf8-state))

       ;; 1. Branchless 8-byte SWAR loop
       (loop for ,i of-type fixnum from 0 below ,loop-end by 8
             for ,c of-type (unsigned-byte 64) = (sb-sys:sap-ref-64 ,sap ,i)
             do
             ,@(when clines
                 `((incf lines (swar:new-line-count ,c))))
             ,@(when cwords
                 `((let* ((ws8 (swar:pack-msb-bits-8
                                (swar:gen-white-space-mask ,c)))
                          (vis8 (swar:pack-msb-bits-8
                                 (swar:gen-ascii-vis-mask ,c)))
                          (sum (the (integer 0 511)
                                    (+ (logxor ws8 #xFF) vis8 ,prev-in-word)))
                          (starts (logandc2 vis8 sum)))
                     (declare (type (unsigned-byte 8) ws8 vis8 starts)
                              (type (integer 0 511) sum))
                     (incf words (swar:fpopcount starts))
                     (setf ,prev-in-word (logand (ash sum -8) 1))
                     (latch-first-event! ws8 vis8 ,any-event ,starts-with-vis))))
             ,@(when (and cchars utf8)
                 (if strict-p
                     `((multiple-value-bind (c-count next-state)
                           (swar:utf8-count-strict ,c ,utf8-state)
                         (incf chars c-count)
                         (setf ,utf8-state next-state)))
                     `((incf chars (swar:utf8-count-fast ,c))))))

       ;; 2. Scalar tail for remaining 0 to 7 bytes
       (when (> ,size ,loop-end)
         (loop for ,j of-type fixnum from ,loop-end below ,size
               for ,b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 ,sap ,j)
               do
               ,@(when clines
                   `((when (= ,b 10) (incf lines))))
               ,@(when cwords
                   `((ascii-word-step! ,b words ,prev-in-word ,any-event
                                       ,starts-with-vis)))
               ,@(when (and cchars utf8)
                   (if strict-p
                       `((multiple-value-bind (end-len next-state)
                             (utf8-step-byte ,b ,utf8-state)
                           (when (> end-len 0) (incf chars))
                           (setf ,utf8-state next-state)))
                       `((unless (= (logand ,b #xC0) #x80)
                           (incf chars)))))))

       ,(cond
          ((and cwords (and cchars strict-p))
           `(values ,(if clines 'lines 'nil)
                    words
                    chars
                    ,prev-in-word
                    ,any-event
                    ,starts-with-vis
                    ,utf8-state))
          (cwords
           `(values ,(if clines 'lines 'nil)
                    words
                    ,(if cchars 'chars 'nil)
                    ,prev-in-word
                    ,any-event
                    ,starts-with-vis))
          ((and cchars strict-p)
           `(values ,(if clines 'lines 'nil)
                    nil
                    chars
                    ,utf8-state))
          (t
           `(values ,(if clines 'lines 'nil)
                    nil
                    ,(if cchars 'chars 'nil)))))))

(defmacro def-swar-kernel (name (&rest args) &key lines words chars utf8)
  (let* ((word-arg (if (member 'init-in-word args) 'init-in-word 0))
         (opt-arg (second (member '&optional args)))
         (opt-sym (if (consp opt-arg) (car opt-arg) opt-arg))
         (utf8-arg (cond ((member 'init-utf8-state args) 'init-utf8-state)
                         ((member 'ed-init-state args) 'ed-init-state)
                         (opt-sym opt-sym)
                         (t 0))))
    `(defun ,name ,args
       (declare (type sb-sys:system-area-pointer sap)
                (type fixnum size)
                ,@(when (member 'init-in-word args)
                    `((type bit init-in-word)))
                ,@(when opt-sym
                    `((type (unsigned-byte 10) ,opt-sym)))
                (optimize (speed 3) (safety 1)))
       (gen-swar-kernel sap size ,lines ,words ,chars ,utf8
                        ,word-arg ,utf8-arg))))


;;; AVX2 helpers

#+avx2
(progn
  (declaim (inline sum-lanes))
  (defun sum-lanes (acc)
    (declare (type u64.4 acc))
    (let* ((lo (u64.2-from-u64.4 acc 0))
           (hi (u64.2-from-u64.4 acc 1))
           (sum (u64.2+ lo hi))
           (max most-positive-fixnum))
      (declare (type u64.2 lo hi sum))
      (the fixnum
           (truncate
            (+ (logand (sse4.1:u64.2-elt sum 0) max)
               (logand (sse4.1:u64.2-elt sum 1) max))
            255))))

  (defmacro ws-bits-32 (chunk v0 v9 v4 v32)
    (let ((c (gensym "C")))
      `(let ((,c ,chunk))
         (the (unsigned-byte 32)
              (u8.32-movemask
               (u8.32-or (u8.32= (u8.32-sat- (u8.32- ,c ,v9) ,v4) ,v0)
                         (u8.32= ,c ,v32)))))))

  (defmacro vis-bits-32 (chunk v0 v33 v93)
    `(the (unsigned-byte 32)
          (u8.32-movemask
           (u8.32= (u8.32-sat- (u8.32- ,chunk ,v33) ,v93) ,v0))))

  (defmacro step-3state-32! (ws-bits vis-bits prev-in-word words-acc
                             any-event starts-with-vis)
    (let ((ws (gensym "WS"))
          (vis (gensym "VIS"))
          (not-ws (gensym "NOT-WS"))
          (sum (gensym "SUM"))
          (starts (gensym "STARTS")))
      `(let* ((,ws ,ws-bits)
              (,vis ,vis-bits)
              (,not-ws (logxor ,ws #xFFFFFFFF))
              (,sum (the (unsigned-byte 34) (+ ,not-ws ,vis ,prev-in-word)))
              (,starts (logandc2 ,vis ,sum)))
         (declare (type (unsigned-byte 32) ,ws ,vis ,not-ws ,starts)
                  (type (unsigned-byte 34) ,sum))
         (incf ,words-acc (fpopcount ,starts))
         (setf ,prev-in-word (logand (ash ,sum -32) 1))
         (latch-first-event! ,ws ,vis ,any-event ,starts-with-vis))))

  (declaim (type s8.32 +v32-m64+ +v32-m96+ +v32-m112+
                 +v32-m63+ +v32-m33+ +v32-m17+ +v32-m12+)
           (type u8.32 +v32-e0+ +v32-ed+ +v32-f0+ +v32-f4+))
  (sb-ext:defglobal +v32-m64+ (s8.32 -64))
  (sb-ext:defglobal +v32-m96+ (s8.32 -96))
  (sb-ext:defglobal +v32-m112+ (s8.32 -112))
  (sb-ext:defglobal +v32-m63+ (s8.32 -63))
  (sb-ext:defglobal +v32-m33+ (s8.32 -33))
  (sb-ext:defglobal +v32-m17+ (s8.32 -17))
  (sb-ext:defglobal +v32-m12+ (s8.32 -12))
  (sb-ext:defglobal +v32-e0+ (u8.32 #xE0))
  (sb-ext:defglobal +v32-ed+ (u8.32 #xED))
  (sb-ext:defglobal +v32-f0+ (u8.32 #xF0))
  (sb-ext:defglobal +v32-f4+ (u8.32 #xF4))

  (defmacro utf8-validate-32 (chunk state)
    (let ((c (gensym "C"))
          (sc (gensym "SC")))
      `(let* ((,c ,chunk)
              (,sc (s8.32! ,c))
              (m-ascii (logxor #xFFFFFFFF (the (unsigned-byte 32) (u8.32-movemask ,c))))
              (m-cont (u8.32-movemask (u8.32! (s8.32> +v32-m64+ ,sc))))
              (m-80-9f (u8.32-movemask (u8.32! (s8.32> +v32-m96+ ,sc))))
              (m-80-8f (u8.32-movemask (u8.32! (s8.32> +v32-m112+ ,sc))))
              (m-ge-c2 (logandc2 (u8.32-movemask (u8.32! (s8.32> ,sc +v32-m63+))) m-ascii))
              (m-ge-e0 (logandc2 (u8.32-movemask (u8.32! (s8.32> ,sc +v32-m33+))) m-ascii))
              (m-ge-f0 (logandc2 (u8.32-movemask (u8.32! (s8.32> ,sc +v32-m17+))) m-ascii))
              (m-ge-f5 (logandc2 (u8.32-movemask (u8.32! (s8.32> ,sc +v32-m12+))) m-ascii))
              (m-lead2 (logxor m-ge-c2 m-ge-e0))
              (m-lead3 (logxor m-ge-e0 m-ge-f0))
              (m-lead4 (logxor m-ge-f0 m-ge-f5))
              (m-e0 (u8.32-movemask (u8.32= ,c +v32-e0+)))
              (m-ed (u8.32-movemask (u8.32= ,c +v32-ed+)))
              (m-f0 (u8.32-movemask (u8.32= ,c +v32-f0+)))
              (m-f4 (u8.32-movemask (u8.32= ,c +v32-f4+))))
         (declare (type u8.32 ,c)
                  (type s8.32 ,sc)
                  (type (unsigned-byte 32) m-ascii m-cont m-80-9f m-80-8f
                        m-ge-c2 m-ge-e0 m-ge-f0 m-ge-f5 m-lead2 m-lead3 m-lead4
                        m-e0 m-ed m-f0 m-f4))
         (swar:utf8-validate-bits 32 m-ascii m-cont m-lead2 m-lead3 m-lead4
                                  m-e0 m-ed m-f0 m-f4 m-80-9f m-80-8f
                                  ,state)))))


;;; AVX-512 helpers

#+avx512
(declaim (inline mask64-bits))

#+avx512
(defun mask64-bits (m)
  (declare (type avx512bw:m8.64 m)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (the (unsigned-byte 64) (avx512bw:m8.64-value m)))

#+avx512
(declaim (inline popcount64))

#+avx512
(defun popcount64 (m)
  (declare (type (unsigned-byte 64) m)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (the (unsigned-byte 64) (fpopcount m)))

#+avx512
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:defglobal +ws-lut+
    (avx512bw:u8.64!
     (sb-ext:%make-simd-pack-512-ub64
      #x20 #x0d0c0b0a0900
      #x20 #x0d0c0b0a0900
      #x20 #x0d0c0b0a0900
      #x20 #x0d0c0b0a0900))))

#+avx512
(sb-ext:defglobal +lf-vec+
  (avx512bw:u8.64 10))

#+avx512
(sb-ext:defglobal +cont-c0+
  (avx512bw:u8.64 #xC0))

#+avx512
(sb-ext:defglobal +cont-80+
  (avx512bw:u8.64 #x80))

#+avx512
(sb-ext:defglobal +utf8-v7f+  (avx512bw:u8.64 #x7F))

#+avx512
(sb-ext:defglobal +utf8-v8f+  (avx512bw:u8.64 #x8F))

#+avx512
(sb-ext:defglobal +utf8-v9f+  (avx512bw:u8.64 #x9F))

#+avx512
(sb-ext:defglobal +utf8-vbf+  (avx512bw:u8.64 #xBF))

#+avx512
(sb-ext:defglobal +utf8-vc1+  (avx512bw:u8.64 #xC1))

#+avx512
(sb-ext:defglobal +utf8-vdf+  (avx512bw:u8.64 #xDF))

#+avx512
(sb-ext:defglobal +utf8-vef+  (avx512bw:u8.64 #xEF))

#+avx512
(sb-ext:defglobal +utf8-vf4+  (avx512bw:u8.64 #xF4))

#+avx512
(sb-ext:defglobal +utf8-ve0+  (avx512bw:u8.64 #xE0))

#+avx512
(sb-ext:defglobal +utf8-ved+  (avx512bw:u8.64 #xED))

#+avx512
(sb-ext:defglobal +utf8-vf0+  (avx512bw:u8.64 #xF0))

#+avx512
(sb-ext:defglobal +ascii-33-vec+ (avx512bw:u8.64 33))

#+avx512
(sb-ext:defglobal +ascii-93-vec+ (avx512bw:u8.64 93))

#+avx512
(declaim (inline ws-bits-512 vis-bits-512))

#+avx512
(defun ws-bits-512 (chunk ws-lut)
  (declare (type avx512bw:u8.64 chunk ws-lut)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits
   (avx512bw:u8.64-mask=
    (avx512bw:u8.64-shuffle ws-lut chunk)
    chunk)))

#+avx512
(defun vis-bits-512 (chunk v33 v93)
  (declare (type avx512bw:u8.64 chunk v33 v93)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits (avx512bw:u8.64-mask<= (avx512bw:u8.64- chunk v33) v93)))

#+avx512
(defmacro step-3state-64! (ws-bits vis-bits prev-in-word words-acc
                           any-event starts-with-vis)
  (let ((ws (gensym "WS"))
        (vis (gensym "VIS"))
        (not-ws (gensym "NOT-WS"))
        (sum (gensym "SUM"))
        (cout (gensym "COUT")))
    `(let* ((,ws ,ws-bits)
            (,vis ,vis-bits)
            (,not-ws (logxor ,ws #xFFFFFFFFFFFFFFFF)))
       (declare (type (unsigned-byte 64) ,ws ,vis ,not-ws))
       (multiple-value-bind (,sum ,cout)
           (sb-bignum:%add-with-carry ,not-ws ,vis ,prev-in-word)
         (declare (type (unsigned-byte 64) ,sum)
                  (type bit ,cout))
         (incf ,words-acc (popcount64 (logandc2 ,vis ,sum)))
         (setf ,prev-in-word ,cout)
         (latch-first-event! ,ws ,vis ,any-event ,starts-with-vis)))))

#+avx512
(declaim (inline line-bits-512))

#+avx512
(defun line-bits-512 (chunk lf-vec)
  (declare (type avx512bw:u8.64 chunk lf-vec)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits (avx512bw:u8.64-mask= chunk lf-vec)))

#+avx512
(declaim (inline cont-bits-512))

#+avx512
(defun cont-bits-512 (chunk c0-vec 80-vec)
  (declare (type avx512bw:u8.64 chunk c0-vec 80-vec)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits
   (avx512bw:u8.64-mask=
    (avx512bw:u8.64-and chunk c0-vec)
    80-vec)))

#+avx512
(declaim (inline utf8-validate-64))

#+avx512
(defun utf8-validate-64 (chunk state v7f v8f v9f vbf vc1 vdf vef vf4 ve0 ved vf0)
  "Validate 64 bytes against exact RFC 3629 UTF-8 rules.
Returns (VALUES END1 END2 END3 END4 VALID-END NEXT-STATE)."
  (declare (type avx512bw:u8.64 chunk v7f v8f v9f vbf vc1 vdf vef vf4 ve0 ved vf0)
           (type (unsigned-byte 10) state)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((m-ascii (mask64-bits (avx512bw:u8.64-mask<= chunk v7f)))
         (m-00-8f (mask64-bits (avx512bw:u8.64-mask<= chunk v8f)))
         (m-00-9f (mask64-bits (avx512bw:u8.64-mask<= chunk v9f)))
         (m-00-bf (mask64-bits (avx512bw:u8.64-mask<= chunk vbf)))
         (m-00-c1 (mask64-bits (avx512bw:u8.64-mask<= chunk vc1)))
         (m-00-df (mask64-bits (avx512bw:u8.64-mask<= chunk vdf)))
         (m-00-ef (mask64-bits (avx512bw:u8.64-mask<= chunk vef)))
         (m-00-f4 (mask64-bits (avx512bw:u8.64-mask<= chunk vf4)))
         (m-80-8f (logxor m-00-8f m-ascii))
         (m-80-9f (logxor m-00-9f m-ascii))
         (m-cont  (logxor m-00-bf m-ascii))
         (m-lead2 (logxor m-00-df m-00-c1))
         (m-lead3 (logxor m-00-ef m-00-df))
         (m-lead4 (logxor m-00-f4 m-00-ef))
         (m-e0    (mask64-bits (avx512bw:u8.64-mask= chunk ve0)))
         (m-ed    (mask64-bits (avx512bw:u8.64-mask= chunk ved)))
         (m-f0    (mask64-bits (avx512bw:u8.64-mask= chunk vf0)))
         (m-f4    (mask64-bits (avx512bw:u8.64-mask= chunk vf4))))
    (declare (type (unsigned-byte 64)
                   m-ascii m-00-8f m-00-9f m-00-bf m-00-c1 m-00-df m-00-ef m-00-f4
                   m-80-8f m-80-9f m-cont m-lead2 m-lead3 m-lead4
                   m-e0 m-ed m-f0 m-f4))
    (swar:utf8-validate-bits 64 m-ascii m-cont m-lead2 m-lead3 m-lead4
                             m-e0 m-ed m-f0 m-f4 m-80-9f m-80-8f state)))


;;; Phase 4: Compile-time Unicode LUTs & 3-tier UTF-8 word classifier

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %pack-lut16-ub64 (vec)
    (declare (optimize (speed 1)))
    (let ((lo 0) (hi 0))
      (dotimes (k 8)
        (setf lo (logior lo (ash (aref vec k) (* k 8)))
              hi (logior hi (ash (aref vec (+ k 8)) (* k 8)))))
      (values lo hi)))

  (defun %make-utf8-ws-lut16 (posixly-p)
    (declare (optimize (speed 1)))
    (let ((hi (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
          (lo (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
      (flet ((mark (byte bit)
               (let ((h (ash byte -4))
                     (l (logand byte #xF)))
                 (setf (aref hi h) (logior (aref hi h) bit)
                       (aref lo l) (logior (aref lo l) bit)))))
        (mark #x80 #x01)
        (mark #x81 #x02)
        (loop for b from #x80 to #x8A
              do (when (or (not posixly-p) (/= b #x87)) (mark b #x04)))
        (dolist (b (if posixly-p '(#xA8 #xA9) '(#xA8 #xA9 #xAF)))
          (mark b #x08))
        (mark #x9F #x10)
        (unless posixly-p (mark #xA0 #x20))
        (mark #x9A #x40))
      (values hi lo)))

  (defun %make-utf8-vis-lut16 ()
    (declare (optimize (speed 1)))
    (let ((mask (guaranteed-visible-utf8-lead-mask))
          (hi (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
          (lo (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
      (setf (aref hi #xC) #x01
            (aref hi #xD) #x02
            (aref hi #xE) #x04
            (aref hi #xF) #x08)
      (loop for col from 0 below 16 do
        (setf (aref lo col)
              (logior (if (logbitp col mask) #x01 0)
                      (if (logbitp (+ 16 col) mask) #x02 0)
                      (if (logbitp (+ 32 col) mask) #x04 0)
                      (if (logbitp (+ 48 col) mask) #x08 0))))
      (values hi lo))))

(declaim (type (simple-array (unsigned-byte 8) (16))
               +vis-hi-bytes+ +vis-lo-bytes+))
(sb-ext:defglobal +vis-hi-bytes+
  #.(nth-value 0 (%make-utf8-vis-lut16)))
(sb-ext:defglobal +vis-lo-bytes+
  #.(nth-value 1 (%make-utf8-vis-lut16)))

#+avx2
(progn
  (declaim (type u8.32 +v32-ws-hi-lut+ +v32-ws-lo-lut+
                 +v32-ws-posix-hi-lut+ +v32-ws-posix-lo-lut+
                 +v32-vis-hi-lut+ +v32-vis-lo-lut+
                 +v32-v0f+ +v32-vc2+ +v32-ve1+ +v32-ve2+ +v32-ve3+
                 +v32-v0+ +v32-v9+ +v32-v4+ +v32-v10+ +v32-v32+ +v32-v33+
                 +v32-v93+))
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:defglobal +v32-ws-hi-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 nil)))
          `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +v32-ws-lo-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 nil)))
          `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +v32-ws-posix-hi-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 t)))
          `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +v32-ws-posix-lo-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 t)))
          `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +v32-vis-hi-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 0 (%make-utf8-vis-lut16)))
          `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +v32-vis-lo-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 1 (%make-utf8-vis-lut16)))
          `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi)))))
  (sb-ext:defglobal +v32-v0f+ (u8.32 #x0F))
  (sb-ext:defglobal +v32-vc2+ (u8.32 #xC2))
  (sb-ext:defglobal +v32-ve1+ (u8.32 #xE1))
  (sb-ext:defglobal +v32-ve2+ (u8.32 #xE2))
  (sb-ext:defglobal +v32-ve3+ (u8.32 #xE3))
  (sb-ext:defglobal +v32-v0+  (u8.32 0))
  (sb-ext:defglobal +v32-v9+  (u8.32 9))
  (sb-ext:defglobal +v32-v4+  (u8.32 4))
  (sb-ext:defglobal +v32-v10+ (u8.32 #x0A))
  (sb-ext:defglobal +v32-v32+ (u8.32 32))
  (sb-ext:defglobal +v32-v33+ (u8.32 33))
  (sb-ext:defglobal +v32-v93+ (u8.32 93)))

#+avx512
(progn
  (declaim (type avx512bw:u8.64
                 +utf8-ws-hi-lut+ +utf8-ws-lo-lut+
                 +utf8-ws-posix-hi-lut+ +utf8-ws-posix-lo-lut+
                 +utf8-vis-hi-lut+ +utf8-vis-lo-lut+
                 +utf8-v7f+ +utf8-v8f+ +utf8-v9f+ +utf8-vbf+
                 +utf8-vc1+ +utf8-vdf+ +utf8-vef+ +utf8-vf4+
                 +utf8-ve0+ +utf8-ved+ +utf8-vf0+
                 +utf8-v0f+ +utf8-vc2+ +utf8-ve1+ +utf8-ve2+ +utf8-ve3+
                 +utf8-v00+ +utf8-v01+ +utf8-v02+ +utf8-v0c+ +utf8-v20+
                 +utf8-v30+ +utf8-v40+))
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:defglobal +utf8-ws-hi-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 nil)))
          `(avx512bw:u8.64!
            (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +utf8-ws-lo-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 nil)))
          `(avx512bw:u8.64!
            (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +utf8-ws-posix-hi-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 t)))
          `(avx512bw:u8.64!
            (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +utf8-ws-posix-lo-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 t)))
          `(avx512bw:u8.64!
            (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +utf8-vis-hi-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 0 (%make-utf8-vis-lut16)))
          `(avx512bw:u8.64!
            (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo ,hi))))
    (sb-ext:defglobal +utf8-vis-lo-lut+
      #.(multiple-value-bind (lo hi)
            (%pack-lut16-ub64 (nth-value 1 (%make-utf8-vis-lut16)))
          `(avx512bw:u8.64!
            (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo ,hi)))))
  (sb-ext:defglobal +utf8-v0f+ (avx512bw:u8.64 #x0F))
  (sb-ext:defglobal +utf8-vc2+ (avx512bw:u8.64 #xC2))
  (sb-ext:defglobal +utf8-ve1+ (avx512bw:u8.64 #xE1))
  (sb-ext:defglobal +utf8-ve2+ (avx512bw:u8.64 #xE2))
  (sb-ext:defglobal +utf8-ve3+ (avx512bw:u8.64 #xE3))
  (sb-ext:defglobal +utf8-v00+ (avx512bw:u8.64 #x00))
  (sb-ext:defglobal +utf8-v01+ (avx512bw:u8.64 #x01))
  (sb-ext:defglobal +utf8-v02+ (avx512bw:u8.64 #x02))
  (sb-ext:defglobal +utf8-v0c+ (avx512bw:u8.64 #x0C))
  (sb-ext:defglobal +utf8-v20+ (avx512bw:u8.64 #x20))
  (sb-ext:defglobal +utf8-v30+ (avx512bw:u8.64 #x30))
  (sb-ext:defglobal +utf8-v40+ (avx512bw:u8.64 #x40)))

(declaim (inline unicode-word-whitespace-code-p
                 unicode-word-visible-code-p
                 decode-utf8-cp
                 utf8-word-state-advance-byte))

(defun unicode-word-whitespace-code-p (cp posixly-correct)
  "Return T if non-ASCII code point CP splits words under UTF-8 wc rules."
  (declare (type (mod 1114112) cp)
           (type boolean posixly-correct)
           (optimize (speed 3) (safety 1)))
  (if posixly-correct
      (and (/= cp #x0085)
           (/= cp #x00A0)
           (/= cp #x2007)
           (/= cp #x202F)
           (unicode-whitespace-code-p cp))
      (and (/= cp #x0085)
           (or (unicode-whitespace-code-p cp) (= cp #x2060)))))

(defun unicode-word-visible-code-p (cp posixly-correct)
  "Return T if non-ASCII code point CP is visible (word-forming) under UTF-8 wc."
  (declare (type (mod 1114112) cp)
           (type boolean posixly-correct)
           (optimize (speed 3) (safety 1)))
  (or (unicode-visible-code-p cp)
      (and posixly-correct
           (or (= cp #x00A0) (= cp #x2007) (= cp #x202F)))))

(defun decode-utf8-cp (sap pos len)
  "Decode valid 2-, 3-, or 4-byte UTF-8 sequence ending at (SAP + POS)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos)
           (type (integer 2 4) len)
           (optimize (speed 3) (safety 1)))
  (let ((b-last (sb-sys:sap-ref-8 sap pos)))
    (ecase len
      (2 (logior (ash (logand (sb-sys:sap-ref-8 sap (1- pos)) #x1F) 6)
                 (logand b-last #x3F)))
      (3 (logior (ash (logand (sb-sys:sap-ref-8 sap (- pos 2)) #x0F) 12)
                 (ash (logand (sb-sys:sap-ref-8 sap (1- pos)) #x3F) 6)
                 (logand b-last #x3F)))
      (4 (logior (ash (logand (sb-sys:sap-ref-8 sap (- pos 3)) #x07) 18)
                 (ash (logand (sb-sys:sap-ref-8 sap (- pos 2)) #x3F) 12)
                 (ash (logand (sb-sys:sap-ref-8 sap (1- pos)) #x3F) 6)
                 (logand b-last #x3F))))))

(defun utf8-word-state-advance-byte (byte next-utf8-state prev-word-state)
  "Update 24-bit UTF-8 word state after consuming incomplete/invalid BYTE."
  (declare (type (unsigned-byte 8) byte)
           (type (unsigned-byte 10) next-utf8-state)
           (type (unsigned-byte 24) prev-word-state)
           (optimize (speed 3) (safety 1)))
  (if (zerop next-utf8-state)
      0
      (let ((extra 0))
        (declare (type (unsigned-byte 24) extra))
        (cond
          ((>= byte #xC2)
           (let ((guar (not (zerop (logand (aref +vis-hi-bytes+ (ash byte -4))
                                           (aref +vis-lo-bytes+ (logand byte #xF)))))))
             (cond
               ((<= byte #xDF)
                (when (= byte #xC2) (setf extra (logior extra (ash 1 10))))
                (when guar (setf extra (logior extra (ash 1 18)))))
               ((<= byte #xEF)
                (case byte
                  (#xE1 (setf extra (logior extra (ash 1 11))))
                  (#xE2 (setf extra (logior extra (ash 1 12))))
                  (#xE3 (setf extra (logior extra (ash 1 13)))))
                (when guar (setf extra (logior extra (ash 1 19)))))
               (t
                (when guar (setf extra (logior extra (ash 1 21))))))))
          ((logbitp 4 next-utf8-state)
           (when (and (logbitp 11 prev-word-state) (= byte #x9A))
             (setf extra (logior extra (ash 1 14))))
           (when (and (logbitp 12 prev-word-state) (= byte #x80))
             (setf extra (logior extra (ash 1 15))))
           (when (and (logbitp 12 prev-word-state) (= byte #x81))
             (setf extra (logior extra (ash 1 16))))
           (when (and (logbitp 13 prev-word-state) (= byte #x80))
             (setf extra (logior extra (ash 1 17))))
           (when (logbitp 19 prev-word-state)
             (setf extra (logior extra (ash 1 20)))))
          ((logbitp 8 next-utf8-state)
           (when (logbitp 21 prev-word-state)
             (setf extra (logior extra (ash 1 22)))))
          ((logbitp 9 next-utf8-state)
           (when (logbitp 22 prev-word-state)
             (setf extra (logior extra (ash 1 23))))))
        (the (unsigned-byte 24) (logior next-utf8-state extra)))))

(defmacro utf8-word-classify-bits
    (width m-ascii m-cont m-lead2 m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4
     m-80-9f m-80-8f m-c2 m-e1 m-e2 m-e3 t-80 t-81 t-e280-b3 t-e281-b3
     t-9a t-a0 guar-lead word-state)
  (declare (optimize (speed 1)))
  (let ((wmask (1- (ash 1 width)))
        (top-bit (1- width))
        (wtype `(unsigned-byte ,width)))
    (labels ((sh1 (expr cexpr)
               `(the ,wtype (logior (logand (ash ,expr 1) ,wmask) ,cexpr)))
             (msb (expr)
               `(ldb (byte 1 ,top-bit) ,expr)))
      `(let ((ws-full (the (unsigned-byte 24) ,word-state)))
         (multiple-value-bind (end1 end2 end3 end4 valid-end utf8-next
                                    ok3-2nd ok4-2nd ok4-3rd)
             (swar:utf8-validate-bits ,width ,m-ascii ,m-cont ,m-lead2 ,m-lead3
                                      ,m-lead4 ,m-e0 ,m-ed ,m-f0 ,m-f4
                                      ,m-80-9f ,m-80-8f (logand ws-full #x3FF))
           (let* ((mc2 ,m-c2)
                  (me1 ,m-e1)
                  (me2 ,m-e2)
                  (me3 ,m-e3)
                  (gl ,guar-lead)
                  (sh-c2 ,(sh1 'mc2 '(ldb (byte 1 10) ws-full)))
                  (c1-ctrl (logand sh-c2 ,m-80-9f))
                  (ws2 (logand sh-c2 ,t-a0))
                  (s-e1-9a (logand ,(sh1 'me1 '(ldb (byte 1 11) ws-full)) ,t-9a))
                  (s-e2-80 (logand ,(sh1 'me2 '(ldb (byte 1 12) ws-full)) ,t-80))
                  (s-e2-81 (logand ,(sh1 'me2 '(ldb (byte 1 12) ws-full)) ,t-81))
                  (s-e3-80 (logand ,(sh1 'me3 '(ldb (byte 1 13) ws-full)) ,t-80))
                  (ws3 (logand end3
                               (logior
                                (logand ,(sh1 's-e1-9a '(ldb (byte 1 14) ws-full))
                                        ,t-80)
                                (logand ,(sh1 's-e2-80 '(ldb (byte 1 15) ws-full))
                                        ,t-e280-b3)
                                (logand ,(sh1 's-e2-81 '(ldb (byte 1 16) ws-full))
                                        ,t-e281-b3)
                                (logand ,(sh1 's-e3-80 '(ldb (byte 1 17) ws-full))
                                        ,t-80))))
                  (g2 (logand gl ,m-lead2))
                  (guar2 (logand ,(sh1 'g2 '(ldb (byte 1 18) ws-full)) end2))
                  (g3-1 (logand gl ,m-lead3))
                  (g3-2 (logand ,(sh1 'g3-1 '(ldb (byte 1 19) ws-full)) ok3-2nd))
                  (guar3 (logand ,(sh1 'g3-2 '(ldb (byte 1 20) ws-full)) end3))
                  (g4-1 (logand gl ,m-lead4))
                  (g4-2 (logand ,(sh1 'g4-1 '(ldb (byte 1 21) ws-full)) ok4-2nd))
                  (g4-3 (logand ,(sh1 'g4-2 '(ldb (byte 1 22) ws-full)) ok4-3rd))
                  (guar4 (logand ,(sh1 'g4-3 '(ldb (byte 1 23) ws-full)) end4))
                  (guar-end (logior guar2 guar3 guar4))
                  (next-word-state
                    (the (unsigned-byte 24)
                         (logior utf8-next
                                 (ash ,(msb 'mc2) 10)
                                 (ash ,(msb 'me1) 11)
                                 (ash ,(msb 'me2) 12)
                                 (ash ,(msb 'me3) 13)
                                 (ash ,(msb 's-e1-9a) 14)
                                 (ash ,(msb 's-e2-80) 15)
                                 (ash ,(msb 's-e2-81) 16)
                                 (ash ,(msb 's-e3-80) 17)
                                 (ash ,(msb 'g2) 18)
                                 (ash ,(msb 'g3-1) 19)
                                 (ash ,(msb 'g3-2) 20)
                                 (ash ,(msb 'g4-1) 21)
                                 (ash ,(msb 'g4-2) 22)
                                 (ash ,(msb 'g4-3) 23)))))
             (declare (type ,wtype mc2 me1 me2 me3 gl sh-c2 c1-ctrl ws2
                            s-e1-9a s-e2-80 s-e2-81 s-e3-80 ws3 g2 guar2
                            g3-1 g3-2 guar3 g4-1 g4-2 g4-3 guar4 guar-end))
             (values end1 end2 end3 end4 valid-end ws2 ws3 c1-ctrl guar-end
                     next-word-state)))))))

(defmacro tier2-filter-vis! (sap i needs-check vis end2 end3 posixly-p)
  (let ((m (gensym "M"))
        (bit (gensym "BIT"))
        (pos (gensym "POS"))
        (cp (gensym "CP")))
    `(let ((,m ,needs-check))
       (declare (type (unsigned-byte 64) ,m))
       (loop until (zerop ,m)
             for ,bit of-type (integer 0 64) = (ftzcnt ,m)
             for ,pos of-type fixnum = (+ ,i ,bit)
             for ,cp of-type (mod 1114112) =
               (cond
                 ((logbitp ,bit ,end2) (decode-utf8-cp ,sap ,pos 2))
                 ((logbitp ,bit ,end3) (decode-utf8-cp ,sap ,pos 3))
                 (t (decode-utf8-cp ,sap ,pos 4)))
             do (unless (unicode-word-visible-code-p ,cp ,posixly-p)
                  (setf ,vis (logxor ,vis (the (unsigned-byte 64)
                                               (ash 1 (logand ,bit 63))))))
                (setf ,m (logand ,m (1- ,m)))))))

(defmacro utf8-word-tail!
    (sap start size words chars lines prev-in-word any-event starts-with-vis
     word-state posixly-p &key count-lines count-chars)
  (let ((j (gensym "J"))
        (b (gensym "B")))
    `(loop for ,j of-type fixnum from ,start below ,size
           for ,b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 ,sap ,j)
           do ,@(when count-lines `((when (= ,b 10) (incf ,lines))))
              (multiple-value-bind (end-len next-utf8)
                  (utf8-step-byte ,b (logand ,word-state #x3FF))
                (cond
                  ((= end-len 1)
                   ,@(when count-chars `((incf ,chars)))
                   (ascii-word-step! ,b ,words ,prev-in-word
                                     ,any-event ,starts-with-vis)
                   (setf ,word-state 0))
                  ((> end-len 1)
                   ,@(when count-chars `((incf ,chars)))
                   (let* ((cp (decode-utf8-cp ,sap ,j end-len))
                          (ws-p (unicode-word-whitespace-code-p cp ,posixly-p))
                          (vis-p (and (not ws-p)
                                      (unicode-word-visible-code-p cp ,posixly-p))))
                     (cond (ws-p
                            (when (zerop ,any-event)
                              (setf ,starts-with-vis 0 ,any-event 1))
                            (setf ,prev-in-word 0))
                           (vis-p
                            (when (zerop ,any-event)
                              (setf ,starts-with-vis 1 ,any-event 1))
                            (when (zerop ,prev-in-word)
                              (incf ,words))
                            (setf ,prev-in-word 1)))
                     (setf ,word-state 0)))
                  (t
                   (setf ,word-state
                         (utf8-word-state-advance-byte ,b next-utf8
                                                       ,word-state))))))))

(defmacro def-utf8-word-swar-kernel (name &key lines chars)
  `(defun ,name (sap size init-in-word
                 &optional (init-state 0) (posixly-correct nil))
     (declare (type sb-sys:system-area-pointer sap)
              (type fixnum size)
              (type bit init-in-word)
              (type (unsigned-byte 24) init-state)
              (type boolean posixly-correct)
              (optimize (speed 3) (safety 1)))
     (let ((loop-end (logandc2 size 7))
           (lines 0)
           (words 0)
           (chars 0)
           (prev-in-word init-in-word)
           (any-event 0)
           (starts-with-vis 0)
           (word-state (logand init-state #xFFFFFF)))
       (declare (type fixnum loop-end lines words chars)
                (type bit prev-in-word any-event starts-with-vis)
                (type (unsigned-byte 24) word-state)
                (ignorable lines chars))
       (loop for i of-type fixnum from 0 below loop-end by 8
             for c of-type (unsigned-byte 64) = (sb-sys:sap-ref-64 sap i)
             for hi of-type (unsigned-byte 64) = (logand c #x8080808080808080)
             do ,@(when lines `((incf lines (swar:new-line-count c))))
                (if (and (zerop word-state) (zerop hi))
                    (let* ((ws8 (swar:pack-msb-bits-8
                                 (swar:gen-white-space-mask c)))
                           (vis8 (swar:pack-msb-bits-8
                                  (swar:gen-ascii-vis-mask c)))
                           (sum (the (integer 0 511)
                                     (+ (logxor ws8 #xFF) vis8 prev-in-word)))
                           (starts (logandc2 vis8 sum)))
                      (declare (type (unsigned-byte 8) ws8 vis8 starts)
                               (type (integer 0 511) sum))
                      (incf words (swar:fpopcount starts))
                      (setf prev-in-word (logand (ash sum -8) 1))
                      (latch-first-event! ws8 vis8 any-event starts-with-vis)
                      ,@(when chars `((incf chars 8))))
                    (let* ((lo (logand c #x7F7F7F7F7F7F7F7F))
                           (m-ascii (swar:pack-msb-bits-8
                                     (logxor hi #x8080808080808080)))
                           (m-ge90 (swar:pack-msb-bits-8
                                   (swar:gen-ge-hi-mask lo hi #x90)))
                           (m-ge-a0 (swar:pack-msb-bits-8
                                     (swar:gen-ge-hi-mask lo hi #xA0)))
                           (m-ge-c0 (swar:pack-msb-bits-8
                                     (swar:gen-ge-hi-mask lo hi #xC0)))
                           (m-ge-c2 (swar:pack-msb-bits-8
                                     (swar:gen-ge-hi-mask lo hi #xC2)))
                           (m-ge-e0 (swar:pack-msb-bits-8
                                     (swar:gen-ge-hi-mask lo hi #xE0)))
                           (m-ge-f0 (swar:pack-msb-bits-8
                                     (swar:gen-ge-hi-mask lo hi #xF0)))
                           (m-ge-f5 (swar:pack-msb-bits-8
                                     (swar:gen-ge-hi-mask lo hi #xF5)))
                           (m-hi8 (swar:pack-msb-bits-8 hi))
                           (m-cont (logxor m-hi8 m-ge-c0))
                           (m-80-8f (logxor m-hi8 m-ge90))
                           (m-80-9f (logxor m-hi8 m-ge-a0))
                           (m-lead2 (logxor m-ge-c2 m-ge-e0))
                           (m-lead3 (logxor m-ge-e0 m-ge-f0))
                           (m-lead4 (logxor m-ge-f0 m-ge-f5))
                           (m-e0 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xE0)))
                           (m-ed (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xED)))
                           (m-f0 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xF0)))
                           (m-f4 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xF4)))
                           (m-c2 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xC2)))
                           (m-e1 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xE1)))
                           (m-e2 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xE2)))
                           (m-e3 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xE3)))
                           (t-80 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #x80)))
                           (t-81 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #x81)))
                           (t-9a (swar:pack-msb-bits-8 (swar:gen-eq-mask c #x9A)))
                           (t-a0 (if posixly-correct
                                     0
                                     (swar:pack-msb-bits-8
                                      (swar:gen-eq-mask c #xA0))))
                           (t-80-8a (swar:pack-msb-bits-8
                                     (logandc2 (swar:gen-ge-hi-mask lo hi #x80)
                                               (swar:gen-ge-hi-mask lo hi #x8B))))
                           (t-a8 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xA8)))
                           (t-a9 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xA9)))
                           (t-87 (swar:pack-msb-bits-8 (swar:gen-eq-mask c #x87)))
                           (t-af (swar:pack-msb-bits-8 (swar:gen-eq-mask c #xAF)))
                           (t-e280-b3
                             (if posixly-correct
                                 (logior (logandc2 t-80-8a t-87) t-a8 t-a9)
                                 (logior t-80-8a t-a8 t-a9 t-af)))
                           (t-9f (swar:pack-msb-bits-8 (swar:gen-eq-mask c #x9F)))
                           (t-e281-b3 (logior t-9f t-a0))
                           (guar-lead
                             (let ((gm 0))
                               (declare (type (unsigned-byte 8) gm))
                               (dotimes (k 8 gm)
                                 (let ((bk (sb-sys:sap-ref-8 sap (+ i k))))
                                   (unless (zerop (logand (aref +vis-hi-bytes+
                                                                (ash bk -4))
                                                          (aref +vis-lo-bytes+
                                                                (logand bk #xF))))
                                     (setf gm (logior gm (the (unsigned-byte 8)
                                                              (ash 1 k))))))))))
                      (declare (type (unsigned-byte 8)
                                     m-ascii m-ge90 m-ge-a0 m-ge-c0 m-ge-c2
                                     m-ge-e0 m-ge-f0 m-ge-f5 m-hi8 m-cont
                                     m-80-8f m-80-9f m-lead2 m-lead3 m-lead4
                                     m-e0 m-ed m-f0 m-f4 m-c2 m-e1 m-e2 m-e3
                                     t-80 t-81 t-9a t-a0 t-80-8a t-a8 t-a9
                                     t-87 t-af t-e280-b3 t-9f t-e281-b3
                                     guar-lead))
                      (multiple-value-bind
                            (end1 end2 end3 end4 valid-end ws2 ws3 c1-ctrl
                             guar-end next-ws)
                          (utf8-word-classify-bits
                           8 m-ascii m-cont m-lead2 m-lead3 m-lead4
                           m-e0 m-ed m-f0 m-f4 m-80-9f m-80-8f
                           m-c2 m-e1 m-e2 m-e3
                           t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0
                           guar-lead word-state)
                        (declare (ignore end1)
                                 (ignorable valid-end))
                        (setf word-state next-ws)
                        ,@(when chars `((incf chars (swar:fpopcount valid-end))))
                        (let* ((ws-ascii (swar:pack-msb-bits-8
                                          (swar:gen-white-space-mask c)))
                               (vis-ascii (swar:pack-msb-bits-8
                                           (swar:gen-ascii-vis-mask c)))
                               (ws-all (logior ws-ascii ws2 ws3))
                               (non-ascii-vis
                                 (logior (logandc2 end2 (logior ws2 c1-ctrl))
                                         (logandc2 end3 ws3)
                                         end4))
                               (needs-check (logandc2 non-ascii-vis guar-end))
                               (vis (logior vis-ascii non-ascii-vis)))
                          (declare (type (unsigned-byte 8)
                                         ws-ascii vis-ascii ws-all
                                         non-ascii-vis needs-check vis))
                          (unless (zerop needs-check)
                            (tier2-filter-vis! sap i needs-check vis end2 end3
                                               posixly-correct))
                          (let* ((sum (the (integer 0 511)
                                           (+ (logxor ws-all #xFF)
                                              vis prev-in-word)))
                                 (starts (logandc2 vis sum)))
                            (declare (type (integer 0 511) sum)
                                     (type (unsigned-byte 8) starts))
                            (incf words (swar:fpopcount starts))
                            (setf prev-in-word (logand (ash sum -8) 1))
                            (latch-first-event! ws-all vis any-event
                                                starts-with-vis)))))))
       (utf8-word-tail! sap loop-end size words chars lines
                        prev-in-word any-event starts-with-vis word-state
                        posixly-correct :count-lines ,lines :count-chars ,chars)
       (values ,(if lines 'lines 'nil)
               words
               ,(if chars 'chars 'nil)
               prev-in-word
               any-event
               starts-with-vis
               word-state))))

#+avx2
(defmacro def-utf8-word-avx2-kernel (name &key lines chars)
  `(defun ,name (sap size init-in-word
                 &optional (init-state 0) (posixly-correct nil))
     (declare (type sb-sys:system-area-pointer sap)
              (type fixnum size)
              (type bit init-in-word)
              (type (unsigned-byte 24) init-state)
              (type boolean posixly-correct)
              (optimize (speed 3) (safety 1)))
     (let ((loop-end (logandc2 size 31))
           (ws-hi-lut (if posixly-correct +v32-ws-posix-hi-lut+ +v32-ws-hi-lut+))
           (ws-lo-lut (if posixly-correct +v32-ws-posix-lo-lut+ +v32-ws-lo-lut+))
           (lines 0)
           (words 0)
           (chars 0)
           (prev-in-word init-in-word)
           (any-event 0)
           (starts-with-vis 0)
           (word-state (logand init-state #xFFFFFF)))
       (declare (type fixnum loop-end lines words chars)
                (type u8.32 ws-hi-lut ws-lo-lut)
                (type bit prev-in-word any-event starts-with-vis)
                (type (unsigned-byte 24) word-state)
                (ignorable lines chars))
       (loop for i of-type fixnum from 0 below loop-end by 32
             for c of-type u8.32 = (u8.32-sap-ref sap i)
             for hi-mask of-type (unsigned-byte 32) = (u8.32-movemask c)
             do ,@(when lines
                    `((incf lines
                            (fpopcount (u8.32-movemask (u8.32= c +v32-v10+))))))
                (let ((ws-ascii (ws-bits-32 c +v32-v0+ +v32-v9+ +v32-v4+ +v32-v32+))
                      (vis-ascii (vis-bits-32 c +v32-v0+ +v32-v33+ +v32-v93+)))
                  (declare (type (unsigned-byte 32) ws-ascii vis-ascii))
                  (if (and (zerop word-state) (zerop hi-mask))
                      (progn
                        (step-3state-32! ws-ascii vis-ascii prev-in-word words
                                         any-event starts-with-vis)
                        ,@(when chars `((incf chars 32))))
                      (let* ((lo-nib (u8.32-and c +v32-v0f+))
                             (hi-nib (u8.32-and
                                      (u8.32! (u64.4-shiftr (u64.4! c) 4))
                                      +v32-v0f+))
                             (ws-tag (u64.4!
                                      (u8.32-and
                                       (u8.32-shuffle ws-hi-lut hi-nib)
                                       (u8.32-shuffle ws-lo-lut lo-nib))))
                             (vis-tag (u8.32-and
                                       (u8.32-shuffle +v32-vis-hi-lut+ hi-nib)
                                       (u8.32-shuffle +v32-vis-lo-lut+ lo-nib)))
                             (t-80 (u8.32-movemask
                                    (u8.32! (u64.4-shiftl ws-tag 7))))
                             (t-81 (u8.32-movemask
                                    (u8.32! (u64.4-shiftl ws-tag 6))))
                             (t-80-8a (u8.32-movemask
                                       (u8.32! (u64.4-shiftl ws-tag 5))))
                             (t-ax (u8.32-movemask
                                    (u8.32! (u64.4-shiftl ws-tag 4))))
                             (t-9f (u8.32-movemask
                                    (u8.32! (u64.4-shiftl ws-tag 3))))
                             (t-a0 (u8.32-movemask
                                    (u8.32! (u64.4-shiftl ws-tag 2))))
                             (t-9a (u8.32-movemask
                                    (u8.32! (u64.4-shiftl ws-tag 1))))
                             (t-e280-b3 (logior t-80-8a t-ax))
                             (t-e281-b3 (logior t-9f t-a0))
                             (guar-lead (logxor #xFFFFFFFF
                                                (u8.32-movemask
                                                 (u8.32= vis-tag +v32-v0+))))
                             (m-c2 (u8.32-movemask (u8.32= c +v32-vc2+)))
                             (m-e1 (u8.32-movemask (u8.32= c +v32-ve1+)))
                             (m-e2 (u8.32-movemask (u8.32= c +v32-ve2+)))
                             (m-e3 (u8.32-movemask (u8.32= c +v32-ve3+)))
                             (sc (s8.32! c))
                             (m-ascii (logxor #xFFFFFFFF hi-mask))
                             (m-cont (u8.32-movemask
                                      (u8.32! (s8.32> +v32-m64+ sc))))
                             (m-80-9f (u8.32-movemask
                                       (u8.32! (s8.32> +v32-m96+ sc))))
                             (m-80-8f (u8.32-movemask
                                       (u8.32! (s8.32> +v32-m112+ sc))))
                             (m-ge-c2 (logandc2
                                       (u8.32-movemask
                                        (u8.32! (s8.32> sc +v32-m63+)))
                                       m-ascii))
                             (m-ge-e0 (logandc2
                                       (u8.32-movemask
                                        (u8.32! (s8.32> sc +v32-m33+)))
                                       m-ascii))
                             (m-ge-f0 (logandc2
                                       (u8.32-movemask
                                        (u8.32! (s8.32> sc +v32-m17+)))
                                       m-ascii))
                             (m-ge-f5 (logandc2
                                       (u8.32-movemask
                                        (u8.32! (s8.32> sc +v32-m12+)))
                                       m-ascii))
                             (m-lead2 (logxor m-ge-c2 m-ge-e0))
                             (m-lead3 (logxor m-ge-e0 m-ge-f0))
                             (m-lead4 (logxor m-ge-f0 m-ge-f5))
                             (m-e0 (u8.32-movemask (u8.32= c +v32-e0+)))
                             (m-ed (u8.32-movemask (u8.32= c +v32-ed+)))
                             (m-f0 (u8.32-movemask (u8.32= c +v32-f0+)))
                             (m-f4 (u8.32-movemask (u8.32= c +v32-f4+))))
                        (declare (type (unsigned-byte 32)
                                       t-80 t-81 t-80-8a t-ax t-9f t-a0 t-9a
                                       t-e280-b3 t-e281-b3 guar-lead m-c2 m-e1
                                       m-e2 m-e3 m-ascii m-cont m-80-9f m-80-8f
                                       m-ge-c2 m-ge-e0 m-ge-f0 m-ge-f5 m-lead2
                                       m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4))
                        (multiple-value-bind
                              (end1 end2 end3 end4 valid-end ws2 ws3 c1-ctrl
                               guar-end next-ws)
                            (utf8-word-classify-bits
                             32 m-ascii m-cont m-lead2 m-lead3 m-lead4
                             m-e0 m-ed m-f0 m-f4 m-80-9f m-80-8f
                             m-c2 m-e1 m-e2 m-e3
                             t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0
                             guar-lead word-state)
                          (declare (ignore end1)
                                   (ignorable valid-end))
                          (setf word-state next-ws)
                          ,@(when chars `((incf chars (fpopcount valid-end))))
                          (let* ((ws-all (logior ws-ascii ws2 ws3))
                                 (non-ascii-vis
                                   (logior (logandc2 end2 (logior ws2 c1-ctrl))
                                           (logandc2 end3 ws3)
                                           end4))
                                 (needs-check (logandc2 non-ascii-vis guar-end))
                                 (vis (logior vis-ascii non-ascii-vis)))
                            (declare (type (unsigned-byte 32)
                                           ws-all non-ascii-vis needs-check vis))
                            (unless (zerop needs-check)
                              (tier2-filter-vis! sap i needs-check vis end2 end3
                                                 posixly-correct))
                            (step-3state-32! ws-all vis prev-in-word words
                                             any-event starts-with-vis)))))))
       (utf8-word-tail! sap loop-end size words chars lines
                        prev-in-word any-event starts-with-vis word-state
                        posixly-correct :count-lines ,lines :count-chars ,chars)
       (values ,(if lines 'lines 'nil)
               words
               ,(if chars 'chars 'nil)
               prev-in-word
               any-event
               starts-with-vis
               word-state))))

#+avx512
(defmacro def-utf8-word-avx512-kernel (name &key lines chars)
  `(defun ,name (sap size init-in-word
                 &optional (init-state 0) (posixly-correct nil))
     (declare (type sb-sys:system-area-pointer sap)
              (type fixnum size)
              (type bit init-in-word)
              (type (unsigned-byte 24) init-state)
              (type boolean posixly-correct)
              (optimize (speed 3) (safety 1)))
     (let ((loop-end (logandc2 size 63))
           (ws-lut +ws-lut+)
           (lf-vec +lf-vec+)
           (v33 +ascii-33-vec+)
           (v93 +ascii-93-vec+)
           (v7f +utf8-v7f+)
           (ws-hi-lut (if posixly-correct
                          +utf8-ws-posix-hi-lut+
                          +utf8-ws-hi-lut+))
           (ws-lo-lut (if posixly-correct
                          +utf8-ws-posix-lo-lut+
                          +utf8-ws-lo-lut+))
           (lines 0)
           (words 0)
           (chars 0)
           (prev-in-word init-in-word)
           (any-event 0)
           (starts-with-vis 0)
           (word-state (logand init-state #xFFFFFF)))
       (declare (type fixnum loop-end)
                (type avx512bw:u8.64 ws-lut lf-vec v33 v93 v7f
                      ws-hi-lut ws-lo-lut)
                (type (unsigned-byte 62) lines words chars)
                (type bit prev-in-word any-event starts-with-vis)
                (type (unsigned-byte 24) word-state)
                (ignorable lf-vec lines chars))
       (loop for i of-type fixnum from 0 below loop-end by 64
             for c of-type avx512bw:u8.64 = (avx512bw:u8.64-sap-ref sap i)
             for m-ascii of-type (unsigned-byte 64) =
               (mask64-bits (avx512bw:u8.64-mask<= c v7f))
             for ws-ascii of-type (unsigned-byte 64) = (ws-bits-512 c ws-lut)
             for vis-ascii of-type (unsigned-byte 64) = (vis-bits-512 c v33 v93)
             do ,@(when lines
                    `((incf lines (popcount64 (line-bits-512 c lf-vec)))))
                (if (and (zerop word-state)
                         (= m-ascii #xFFFFFFFFFFFFFFFF))
                    (progn
                      (step-3state-64! ws-ascii vis-ascii prev-in-word words
                                       any-event starts-with-vis)
                      ,@(when chars `((incf chars 64))))
                    (let* ((lo-nib (avx512bw:u8.64-and c +utf8-v0f+))
                           (hi-nib (avx512bw:u8.64-and
                                    (avx512bw:u8.64!
                                     (avx512bw:u16.32-shiftr
                                      (avx512bw:u16.32! c) 4))
                                    +utf8-v0f+))
                           (ws-tag (avx512bw:u8.64-and
                                    (avx512bw:u8.64-shuffle ws-hi-lut hi-nib)
                                    (avx512bw:u8.64-shuffle ws-lo-lut lo-nib)))
                           (vis-tag (avx512bw:u8.64-and
                                     (avx512bw:u8.64-shuffle +utf8-vis-hi-lut+
                                                             hi-nib)
                                     (avx512bw:u8.64-shuffle +utf8-vis-lo-lut+
                                                             lo-nib)))
                           (t-80 (mask64-bits
                                  (avx512bw:u8.64-mask/=
                                   (avx512bw:u8.64-and ws-tag +utf8-v01+)
                                   +utf8-v00+)))
                           (t-81 (mask64-bits
                                  (avx512bw:u8.64-mask/=
                                   (avx512bw:u8.64-and ws-tag +utf8-v02+)
                                   +utf8-v00+)))
                           (t-e280-b3 (mask64-bits
                                       (avx512bw:u8.64-mask/=
                                        (avx512bw:u8.64-and ws-tag +utf8-v0c+)
                                        +utf8-v00+)))
                           (t-e281-b3 (mask64-bits
                                       (avx512bw:u8.64-mask/=
                                        (avx512bw:u8.64-and ws-tag +utf8-v30+)
                                        +utf8-v00+)))
                           (t-9a (mask64-bits
                                  (avx512bw:u8.64-mask/=
                                   (avx512bw:u8.64-and ws-tag +utf8-v40+)
                                   +utf8-v00+)))
                           (t-a0 (mask64-bits
                                  (avx512bw:u8.64-mask/=
                                   (avx512bw:u8.64-and ws-tag +utf8-v20+)
                                   +utf8-v00+)))
                           (guar-lead (mask64-bits
                                       (avx512bw:u8.64-mask/= vis-tag +utf8-v00+)))
                           (m-00-8f (mask64-bits (avx512bw:u8.64-mask<= c +utf8-v8f+)))
                           (m-00-9f (mask64-bits (avx512bw:u8.64-mask<= c +utf8-v9f+)))
                           (m-00-bf (mask64-bits (avx512bw:u8.64-mask<= c +utf8-vbf+)))
                           (m-00-c1 (mask64-bits (avx512bw:u8.64-mask<= c +utf8-vc1+)))
                           (m-00-df (mask64-bits (avx512bw:u8.64-mask<= c +utf8-vdf+)))
                           (m-00-ef (mask64-bits (avx512bw:u8.64-mask<= c +utf8-vef+)))
                           (m-00-f4 (mask64-bits (avx512bw:u8.64-mask<= c +utf8-vf4+)))
                           (m-80-8f (logxor m-00-8f m-ascii))
                           (m-80-9f (logxor m-00-9f m-ascii))
                           (m-cont  (logxor m-00-bf m-ascii))
                           (m-lead2 (logxor m-00-df m-00-c1))
                           (m-lead3 (logxor m-00-ef m-00-df))
                           (m-lead4 (logxor m-00-f4 m-00-ef))
                           (m-e0    (mask64-bits (avx512bw:u8.64-mask= c +utf8-ve0+)))
                           (m-ed    (mask64-bits (avx512bw:u8.64-mask= c +utf8-ved+)))
                           (m-f0    (mask64-bits (avx512bw:u8.64-mask= c +utf8-vf0+)))
                           (m-f4    (mask64-bits (avx512bw:u8.64-mask= c +utf8-vf4+)))
                           (m-c2    (mask64-bits (avx512bw:u8.64-mask= c +utf8-vc2+)))
                           (m-e1    (mask64-bits (avx512bw:u8.64-mask= c +utf8-ve1+)))
                           (m-e2    (mask64-bits (avx512bw:u8.64-mask= c +utf8-ve2+)))
                           (m-e3    (mask64-bits (avx512bw:u8.64-mask= c +utf8-ve3+))))
                      (declare (type (unsigned-byte 64)
                                     t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0
                                     guar-lead m-00-8f m-00-9f m-00-bf m-00-c1
                                     m-00-df m-00-ef m-00-f4 m-80-8f m-80-9f
                                     m-cont m-lead2 m-lead3 m-lead4
                                     m-e0 m-ed m-f0 m-f4 m-c2 m-e1 m-e2 m-e3))
                      (multiple-value-bind
                            (end1 end2 end3 end4 valid-end ws2 ws3 c1-ctrl
                             guar-end next-ws)
                          (utf8-word-classify-bits
                           64 m-ascii m-cont m-lead2 m-lead3 m-lead4
                           m-e0 m-ed m-f0 m-f4 m-80-9f m-80-8f
                           m-c2 m-e1 m-e2 m-e3
                           t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0
                           guar-lead word-state)
                        (declare (ignore end1)
                                 (ignorable valid-end))
                        (setf word-state next-ws)
                        ,@(when chars `((incf chars (popcount64 valid-end))))
                        (let* ((ws-all (logior ws-ascii ws2 ws3))
                               (non-ascii-vis
                                 (logior (logandc2 end2 (logior ws2 c1-ctrl))
                                         (logandc2 end3 ws3)
                                         end4))
                               (needs-check (logandc2 non-ascii-vis guar-end))
                               (vis (logior vis-ascii non-ascii-vis)))
                          (declare (type (unsigned-byte 64)
                                         ws-all non-ascii-vis needs-check vis))
                          (unless (zerop needs-check)
                            (tier2-filter-vis! sap i needs-check vis end2 end3
                                               posixly-correct))
                          (step-3state-64! ws-all vis prev-in-word words
                                           any-event starts-with-vis))))))
       (utf8-word-tail! sap loop-end size words chars lines
                        prev-in-word any-event starts-with-vis word-state
                        posixly-correct :count-lines ,lines :count-chars ,chars)
       (values ,(if lines '(the fixnum lines) 'nil)
               (the fixnum words)
               ,(if chars '(the fixnum chars) 'nil)
               prev-in-word
               any-event
               starts-with-vis
               word-state))))

;;; kernels/common.cl ends here
