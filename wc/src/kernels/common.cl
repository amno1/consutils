;;; kernels/common.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Shared SIMD and SWAR kernel helpers for AVX2, AVX-512, and Generic backends.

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

(defmacro step-3state-swar! (ws-80 vis-80 prev-in-word words-acc
                             any-event starts-with-vis)
  "3-state branchless word transition directly on 64-bit #x80-lane masks.
Zero IMULs; works for both ASCII Tier 0 and UTF-8 SWAR."
  (let ((ws (gensym "WS"))
        (vis (gensym "VIS"))
        (not-ws (gensym "NOT-WS"))
        (not-ws-ff (gensym "NOT-WS-FF"))
        (vis0 (gensym "VIS0"))
        (sum (gensym "SUM"))
        (cout (gensym "COUT")))
    `(let* ((,ws ,ws-80)
            (,vis ,vis-80)
            (,not-ws (logxor ,ws #x8080808080808080))
            (,not-ws-ff (logior ,not-ws
                                (ldb (byte 64 0)
                                     (- ,not-ws (ash ,not-ws -7)))))
            (,vis0 (ash ,vis -7)))
       (declare (type (unsigned-byte 64) ,ws ,vis ,not-ws ,not-ws-ff ,vis0))
       (multiple-value-bind (,sum ,cout)
           (sb-bignum:%add-with-carry ,not-ws-ff ,vis0 ,prev-in-word)
         (declare (type (unsigned-byte 64) ,sum)
                  (type bit ,cout))
         (incf ,words-acc (swar:fpopcount (logandc2 ,vis0 ,sum)))
         (setf ,prev-in-word ,cout)
         (latch-first-event! ,ws ,vis ,any-event ,starts-with-vis)))))

(defmacro ascii-word-step! (byte words prev-in-word any-event starts-with-vis)
  (let ((b (gensym "B"))
        (ws-p (gensym "WS-P"))
        (vis-p (gensym "VIS-P")))
    `(let* ((,b ,byte)
            (,ws-p (or (= ,b 32) (<= 9 ,b 13)))
            (,vis-p (< ,b 128)))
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

;;; The C locale

;; A word in the C locale is a run of bytes with no white space in it, so the
;; kernels keep one mask, that of the white space.  A word starts where a byte
;; is not white space and the byte before it is, and one bit or one vector
;; carries that over to the next chunk.  White space is 9 to 13, 32 and the
;; no-break space #xA0, which POSIXLY_CORRECT takes away.

(declaim (inline c-nbsp))
(defun c-nbsp (posixly-correct)
  "The byte that is white space besides 9 to 13 and 32.  It is the no-break
space, or 32 again when POSIXLY-CORRECT is true."
  (if posixly-correct 32 #xA0))

(defmacro c-space-p (byte nbsp)
  "True if BYTE is white space in the C locale.  NBSP is what C-NBSP returns."
  (let ((b (gensym "B")))
    `(let ((,b ,byte))
       (or (= ,b 32) (<= 9 ,b 13) (= ,b ,nbsp)))))

(defmacro c-word-step! (byte nbsp words in-word)
  "Count BYTE in WORDS.  IN-WORD is 1 when the byte before it is in a word,
and NBSP is the byte from C-NBSP."
  (let ((now (gensym "NOW")))
    `(let ((,now (if (c-space-p ,byte ,nbsp) 0 1)))
       (incf ,words (logandc2 ,now ,in-word))
       (setf ,in-word ,now))))

(defmacro c-word-values (lines words chars in-word sap size nbsp)
  "The values of a C-locale kernel that counts words.  The last two tell the
scheduler if there are any bytes, and if the first of them is in a word."
  `(values ,lines ,words ,chars ,in-word
           (if (plusp ,size) 1 0)
           (if (and (plusp ,size)
                    (not (c-space-p (sb-sys:sap-ref-8 ,sap 0) ,nbsp)))
               1
               0)))

(defmacro c-word-tail (sap from size nbsp words in-word &optional lines)
  "Count the bytes of SAP from FROM up to SIZE one at a time and return the
kernel's values.  WORDS, IN-WORD and LINES are what was counted before them."
  `(loop with words of-type fixnum = ,words
         with in-word of-type bit = ,in-word
         ,@(when lines `(with lines of-type fixnum = ,lines))
         for j of-type fixnum from ,from below ,size
         for byte of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 ,sap j)
         do ,@(when lines `((when (= byte 10) (incf lines))))
            (c-word-step! byte ,nbsp words in-word)
         finally (return (c-word-values ,(if lines 'lines nil) words nil
                                        in-word ,sap ,size ,nbsp))))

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

(defmacro step-ascii-swar! (chunk prev words any start)
  "Count the word starts in the 8 ASCII bytes of CHUNK."
  (let ((ws (gensym "WS")))
    `(let ((,ws (swar:gen-white-space-mask ,chunk)))
       (declare (type (unsigned-byte 64) ,ws))
       (step-3state-swar! ,ws (swar:gen-ascii-vis-mask ,chunk ,ws)
                          ,prev ,words ,any ,start))))

(defmacro c-word-starts-swar! (chunk nbsps prev-ws words)
  "Count in WORDS the words that start in the 8 bytes of CHUNK.  NBSPS has the
byte from C-NBSP in every lane, and PREV-WS is #x80 after white space."
  (let ((ws (gensym "WS")))
    `(let ((,ws (logior (swar:gen-white-space-mask ,chunk)
                        (swar:gen-eq-mask (logxor ,chunk ,nbsps) 0))))
       (declare (type (unsigned-byte 64) ,ws))
       (incf ,words (swar:word-crossing-count ,ws ,prev-ws))
       (setf ,prev-ws (ldb (byte 8 56) ,ws)))))

(defmacro %swar-kernel-word ((c prev-ws nbsps state) clines cwords mode)
  "Count the 8 bytes of the word C.  CLINES and CWORDS say if lines and words
are counted, and MODE is :STRICT, :FAST or NIL for the characters.  The other
parameters are the kernel's state variables."
  `(progn
     ,@(when clines
         `((incf lines (swar:new-line-count ,c))))
     ,@(when cwords
         `((c-word-starts-swar! ,c ,nbsps ,prev-ws words)))
     ,@(case mode
         (:strict `((multiple-value-bind (c-count next-state)
                        (swar:utf8-count-strict ,c ,state)
                      (incf chars c-count)
                      (setf ,state next-state))))
         (:fast `((incf chars (swar:utf8-count-fast ,c)))))))

(defmacro %swar-kernel-byte ((b in-word nbsp state) clines cwords mode)
  "Count the byte B.  The parameters are as in %SWAR-KERNEL-WORD."
  `(progn
     ,@(when clines
         `((when (= ,b 10) (incf lines))))
     ,@(when cwords
         `((c-word-step! ,b ,nbsp words ,in-word)))
     ,@(case mode
         (:strict `((multiple-value-bind (end-len next-state)
                        (utf8-step-byte ,b ,state)
                      (when (> end-len 0) (incf chars))
                      (setf ,state next-state))))
         (:fast `((unless (= (logand ,b #xC0) #x80)
                    (incf chars)))))))

(defmacro %swar-kernel-values (state clines cchars strict-p)
  "Return the values of a kernel that counts what CLINES and CCHARS say, and no
words.  With STRICT-P the UTF-8 state is returned as well."
  (if (and cchars strict-p)
      `(values ,(if clines 'lines 'nil) nil chars ,state)
      `(values ,(if clines 'lines 'nil) nil ,(if cchars 'chars 'nil))))

(defmacro gen-swar-kernel
    (sap size clines cwords cchars utf8
     &optional (init-in-word 0) (init-utf8-state 0) posixly-correct)
  (let* ((strict-p (and utf8 (or (eq utf8 'strict)
                                 (and (consp utf8)
                                      (or (eq (car utf8) 'quote)
                                          (eq (car utf8) 'function))
                                      (eq (cadr utf8) 'strict)))))
         (mode (and cchars utf8 (if strict-p :strict :fast)))
         (loop-end (gensym "LOOP-END"))
         (i (gensym "I"))
         (c (gensym "C"))
         (j (gensym "J"))
         (b (gensym "B"))
         (nbsp (gensym "NBSP"))
         (nbsps (gensym "NBSPS"))
         (prev-ws (gensym "PREV-WS"))
         (in-word (gensym "IN-WORD"))
         (utf8-state (gensym "UTF8-STATE")))
    `(let* ((,loop-end (logandc2 ,size 7))
            ,@(when clines `((lines 0)))
            ,@(when cwords
                `((words 0)
                  (,nbsp (c-nbsp ,posixly-correct))
                  (,nbsps (* ,nbsp #x0101010101010101))
                  (,prev-ws (if (zerop ,init-in-word) #x80 0))
                  (,in-word 0)))
            ,@(when cchars `((chars ,(if (not utf8) size 0))))
            (,utf8-state (logand ,init-utf8-state #x3FF)))
       (declare (type fixnum ,loop-end
                      ,@(when clines `(lines))
                      ,@(when cwords `(words))
                      ,@(when cchars `(chars)))
                ,@(when cwords
                    `((type (unsigned-byte 8) ,nbsp ,prev-ws)
                      (type (unsigned-byte 64) ,nbsps)
                      (type bit ,in-word)))
                (type (unsigned-byte 10) ,utf8-state)
                (ignorable ,utf8-state))

       ;; 1. Branchless 8-byte SWAR loop
       (loop for ,i of-type fixnum from 0 below ,loop-end by 8
             for ,c of-type (unsigned-byte 64) = (sb-sys:sap-ref-64 ,sap ,i)
             do (%swar-kernel-word (,c ,prev-ws ,nbsps ,utf8-state)
                                   ,clines ,cwords ,mode))
       ,@(when cwords `((setf ,in-word (if (zerop ,prev-ws) 1 0))))

       ;; 2. Scalar tail for remaining 0 to 7 bytes
       (when (> ,size ,loop-end)
         (loop for ,j of-type fixnum from ,loop-end below ,size
               for ,b of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 ,sap ,j)
               do (%swar-kernel-byte (,b ,in-word ,nbsp ,utf8-state)
                                     ,clines ,cwords ,mode)))

       ,(if cwords
            `(c-word-values ,(if clines 'lines 'nil) words
                            ,(if cchars 'chars 'nil)
                            ,in-word ,sap ,size ,nbsp)
            `(%swar-kernel-values ,utf8-state ,clines ,cchars ,strict-p)))))

(defmacro def-swar-kernel (name (&rest args) &key lines words chars utf8)
  (let* ((word-arg (if (member 'init-in-word args) 'init-in-word 0))
         (posixly-arg (car (member 'posixly-correct
                                   (mapcar (lambda (arg)
                                             (if (consp arg) (car arg) arg))
                                           args))))
         (opt-arg (second (member '&optional args)))
         (opt-sym (if (consp opt-arg) (car opt-arg) opt-arg))
         (state-sym (if (eq opt-sym posixly-arg) nil opt-sym))
         (utf8-arg (cond ((member 'init-utf8-state args) 'init-utf8-state)
                         ((member 'ed-init-state args) 'ed-init-state)
                         (state-sym state-sym)
                         (t 0))))
    `(defun ,name ,args
       (declare (type sb-sys:system-area-pointer sap)
                (type fixnum size)
                ,@(when (member 'init-in-word args)
                    `((type bit init-in-word)))
                ,@(when posixly-arg
                    `((type boolean ,posixly-arg)))
                ,@(when state-sym
                    `((type (unsigned-byte 10) ,state-sym)))
                (optimize (speed 3) (safety 1)))
       (gen-swar-kernel sap size ,lines ,words ,chars ,utf8
                        ,word-arg ,utf8-arg ,posixly-arg))))


;;; AVX2 helpers

#+wc-avx2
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

  (defmacro c-ws-32 (chunk v0 v4 v9 v32 vnbsp)
    "The white space lanes of the 32 bytes of CHUNK, with all bits set."
    (let ((c (gensym "C")))
      `(let ((,c ,chunk))
         (u8.32-or (u8.32= (u8.32-sat- (u8.32- ,c ,v9) ,v4) ,v0)
                   (u8.32-or (u8.32= ,c ,v32) (u8.32= ,c ,vnbsp))))))

  (defmacro c-starts-32 (ws prev)
    "The lanes where a word starts.  WS and PREV are the white space lanes of
these 32 bytes and of the 32 before them."
    `(u8.32-andc1 ,ws (u8.32-alignr ,ws (u8.32-permute128 ,prev ,ws #x21) 15)))

  (defmacro add-lanes! (sum lanes v0)
    "Add the set lanes of LANES to SUM, which SUM-LANES turns into a count."
    `(setf ,sum (u64.4+ ,sum (u8.32-sad ,lanes ,v0))))

  (defmacro ws-bits-32 (chunk v0 v9 v4 v32)
    (let ((c (gensym "C")))
      `(let ((,c ,chunk))
         (the (unsigned-byte 32)
              (u8.32-movemask
               (u8.32-or (u8.32= (u8.32-sat- (u8.32- ,c ,v9) ,v4) ,v0)
                         (u8.32= ,c ,v32)))))))

  (defmacro vis-bits-32 (hi-mask ws)
    "The ASCII bytes that are not in WS.  HI-MASK marks the other bytes."
    ;; White space is always ASCII, so XOR takes it away.
    `(the (unsigned-byte 32)
          (logxor ,hi-mask #xFFFFFFFF ,ws)))

  (defmacro step-ascii-32! (ws-bits hi-mask prev words any start)
    "Count the word starts in 32 bytes.  WS-BITS marks their white space and
HI-MASK the bytes over 127."
    (let ((ws (gensym "WS")))
      `(let ((,ws ,ws-bits))
         (declare (type (unsigned-byte 32) ,ws))
         (step-3state-32! ,ws (vis-bits-32 ,hi-mask ,ws)
                          ,prev ,words ,any ,start))))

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
  (define-symbol-macro +v32-m64+ (s8.32 -64))
  (define-symbol-macro +v32-m96+ (s8.32 -96))
  (define-symbol-macro +v32-m112+ (s8.32 -112))
  (define-symbol-macro +v32-m63+ (s8.32 -63))
  (define-symbol-macro +v32-m33+ (s8.32 -33))
  (define-symbol-macro +v32-m17+ (s8.32 -17))
  (define-symbol-macro +v32-m12+ (s8.32 -12))
  (define-symbol-macro +v32-e0+ (u8.32 #xE0))
  (define-symbol-macro +v32-ed+ (u8.32 #xED))
  (define-symbol-macro +v32-f0+ (u8.32 #xF0))
  (define-symbol-macro +v32-f4+ (u8.32 #xF4))

  (defmacro utf8-validate-32 (chunk state)
    (let ((c (gensym "C"))
          (sc (gensym "SC")))
      `(let* ((,c ,chunk)
              (,sc (s8.32! ,c))
              (m-ascii (logxor #xFFFFFFFF
                               (the (unsigned-byte 32) (u8.32-movemask ,c))))
              (m-cont (u8.32-movemask (u8.32! (s8.32> +v32-m64+ ,sc))))
              (m-80-9f (u8.32-movemask (u8.32! (s8.32> +v32-m96+ ,sc))))
              (m-80-8f (u8.32-movemask (u8.32! (s8.32> +v32-m112+ ,sc))))
              (m-ge-c2 (logandc2 (u8.32-movemask
                                  (u8.32! (s8.32> ,sc +v32-m63+))) m-ascii))
              (m-ge-e0 (logandc2 (u8.32-movemask
                                  (u8.32! (s8.32> ,sc +v32-m33+))) m-ascii))
              (m-ge-f0 (logandc2 (u8.32-movemask
                                  (u8.32! (s8.32> ,sc +v32-m17+))) m-ascii))
              (m-ge-f5 (logandc2 (u8.32-movemask
                                  (u8.32! (s8.32> ,sc +v32-m12+))) m-ascii))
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

#+wc-avx512
(declaim (inline mask64-bits))

#+wc-avx512
(defun mask64-bits (m)
  (declare (type avx512bw:m8.64 m)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (the (unsigned-byte 64) (avx512bw:m8.64-value m)))

#+wc-avx512
(declaim (inline popcount64))

#+wc-avx512
(defun popcount64 (m)
  (declare (type (unsigned-byte 64) m)
           (optimize (speed 3) (safety 1)))
  (the (unsigned-byte 64) (fpopcount m)))

;;; The vector constants are symbol macros, so that each use is a constant in
;;; the code, which SBCL can load with a broadcast.  A global would be a boxed
;;; object on the heap, where a vector load can straddle a cache line.
#+wc-avx512
(define-symbol-macro +ws-lut+
  (avx512bw:u8.64!
   (sb-ext:%make-simd-pack-512-ub64
    #x20 #x0d0c0b0a0900
    #x20 #x0d0c0b0a0900
    #x20 #x0d0c0b0a0900
    #x20 #x0d0c0b0a0900)))

#+wc-avx512
(define-symbol-macro +lf-vec+
  (avx512bw:u8.64 10))

#+wc-avx512
(define-symbol-macro +cont-c0+
  (avx512bw:u8.64 #xC0))

#+wc-avx512
(define-symbol-macro +cont-80+
  (avx512bw:u8.64 #x80))

#+wc-avx512
(define-symbol-macro +utf8-v7f+  (avx512bw:u8.64 #x7F))

#+wc-avx512
(define-symbol-macro +utf8-v8f+  (avx512bw:u8.64 #x8F))

#+wc-avx512
(define-symbol-macro +utf8-v9f+  (avx512bw:u8.64 #x9F))

#+wc-avx512
(define-symbol-macro +utf8-vbf+  (avx512bw:u8.64 #xBF))

#+wc-avx512
(define-symbol-macro +utf8-vc1+  (avx512bw:u8.64 #xC1))

#+wc-avx512
(define-symbol-macro +utf8-vdf+  (avx512bw:u8.64 #xDF))

#+wc-avx512
(define-symbol-macro +utf8-vef+  (avx512bw:u8.64 #xEF))

#+wc-avx512
(define-symbol-macro +utf8-vf4+  (avx512bw:u8.64 #xF4))

#+wc-avx512
(define-symbol-macro +utf8-ve0+  (avx512bw:u8.64 #xE0))

#+wc-avx512
(define-symbol-macro +utf8-ved+  (avx512bw:u8.64 #xED))

#+wc-avx512
(define-symbol-macro +utf8-vf0+  (avx512bw:u8.64 #xF0))

#+wc-avx512
(declaim (inline ws-bits-512))

#+wc-avx512
(defun ws-bits-512 (chunk ws-lut)
  (declare (type avx512bw:u8.64 chunk ws-lut)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits
   (avx512bw:u8.64-mask=
    (avx512bw:u8.64-shuffle ws-lut chunk)
    chunk)))

#+wc-avx512
(defmacro step-ascii-64! (ws-bits ascii prev words any start)
  "Count the word starts in 64 bytes.  WS-BITS marks their white space and
ASCII the bytes under 128."
  (let ((ws (gensym "WS")))
    `(let ((,ws ,ws-bits))
       (declare (type (unsigned-byte 64) ,ws))
       ;; White space is always ASCII, so XOR takes it away.
       (step-3state-64! ,ws (logxor ,ascii ,ws)
                        ,prev ,words ,any ,start))))

#+wc-avx512
(defmacro c-ws-64 (chunk ws-lut vnbsp)
  "The white space mask of the 64 bytes of CHUNK."
  (let ((c (gensym "C")))
    `(let ((,c ,chunk))
       (logior (ws-bits-512 ,c ,ws-lut)
               (mask64-bits (avx512bw:u8.64-mask= ,c ,vnbsp))))))

#+wc-avx512
(defmacro c-starts-64 (ws prev-ws)
  "The mask of the bytes where a word starts.  WS is the white space mask, and
PREV-WS is 1 when the byte before these 64 is white space."
  `(logandc2 (logior (ldb (byte 64 0) (ash ,ws 1)) ,prev-ws) ,ws))

#+wc-avx512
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

#+wc-avx512
(declaim (inline line-bits-512))

#+wc-avx512
(defun line-bits-512 (chunk lf-vec)
  (declare (type avx512bw:u8.64 chunk lf-vec)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits (avx512bw:u8.64-mask= chunk lf-vec)))

#+wc-avx512
(declaim (inline cont-bits-512))

#+wc-avx512
(defun cont-bits-512 (chunk c0-vec 80-vec)
  (declare (type avx512bw:u8.64 chunk c0-vec 80-vec)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mask64-bits
   (avx512bw:u8.64-mask=
    (avx512bw:u8.64-and chunk c0-vec)
    80-vec)))

#+wc-avx512
(declaim (inline utf8-validate-64))

#+wc-avx512
(defun utf8-validate-64
    (chunk state v7f v8f v9f vbf vc1 vdf vef vf4 ve0 ved vf0)
  "Validate 64 bytes against exact RFC 3629 UTF-8 rules.
Returns (VALUES END1 END2 END3 END4 VALID-END NEXT-STATE)."
  (declare (type avx512bw:u8.64 chunk v7f v8f v9f vbf vc1 vdf vef vf4 ve0 ved
                 vf0)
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
                   m-ascii m-00-8f m-00-9f m-00-bf m-00-c1 m-00-df m-00-ef
                   m-00-f4
                   m-80-8f m-80-9f m-cont m-lead2 m-lead3 m-lead4
                   m-e0 m-ed m-f0 m-f4))
    (swar:utf8-validate-bits 64 m-ascii m-cont m-lead2 m-lead3 m-lead4
                             m-e0 m-ed m-f0 m-f4 m-80-9f m-80-8f state)))


;;; Code point predicates on top of CHARACTER-CLASSES. Needed at compile time
;;; by the LUT builders below.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (declaim (inline unicode-visible-code-p unicode-whitespace-code-p))

  (defun unicode-visible-code-p (code)
    "Return T if code point CODE is visible and not whitespace."
    (declare (type (mod 1114112) code)
             (optimize (speed 3) (safety 1)))
    (locally (declare (inline character-classes:visible-char-p))
      (character-classes:visible-char-p (code-char code) :unicode)))

  (defun unicode-whitespace-code-p (code)
    "Return T if code point CODE has the White_Space property."
    (declare (type (mod 1114112) code)
             (optimize (speed 3) (safety 1)))
    (locally (declare (inline character-classes:whitespace-char-p))
      (character-classes:whitespace-char-p (code-char code) :unicode)))

  (defun %utf8-lead-range (lead)
    "Return the first and last code point encoded with UTF-8 lead byte LEAD.
The range is empty, first above last, when LEAD is not a valid lead byte."
    (declare (type (unsigned-byte 8) lead))
    (cond ((<= #xC2 lead #xDF)
           (let ((base (ash (logand lead #x1F) 6)))
             (values base (+ base #x3F))))
          ((<= #xE0 lead #xEF)
           (let ((base (ash (logand lead #x0F) 12)))
             (values (max base #x0800)
                     (min (+ base #xFFF) (if (= lead #xED) #xD7FF #xFFFF)))))
          ((<= #xF0 lead #xF4)
           (let ((base (ash (logand lead #x07) 18)))
             (values (max base #x10000) (min (+ base #x3FFFF) #x10FFFF))))
          (t (values 1 0))))

  (defun %utf8-lead-visible-p (lead)
    "Return T if every code point under lead byte LEAD is visible, not counting
C1 controls and whitespace."
    (declare (type (unsigned-byte 8) lead))
    (multiple-value-bind (lo hi) (%utf8-lead-range lead)
      (declare (type (integer 0 #x10FFFF) lo hi))
      (and (<= lo hi)
           (loop for cp of-type (integer 0 #x110000) from lo to hi
                 always (or (<= #x80 cp #x9F)
                            (unicode-whitespace-code-p cp)
                            (unicode-visible-code-p cp))))))

  (defun guaranteed-visible-utf8-lead-mask ()
    "Return a 64-bit mask over the UTF-8 lead bytes #xC0..#xFF.
Bit (- LEAD #xC0) is set when every code point under LEAD is visible, not
counting C1 controls and whitespace."
    ;; The 64-bit mask is boxed as the return value.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (loop with mask of-type (unsigned-byte 64) = 0
          for lead of-type (integer 0 256) from #xC0 to #xFF
          for bit of-type (integer 0 64) from 0
          when (%utf8-lead-visible-p lead)
            do (setf mask (logior mask (ash 1 (the (integer 0 63) bit))))
          finally (return mask))))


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
    (let ((hi (make-array 16 :element-type '(unsigned-byte 8)
                          :initial-element 0))
          (lo (make-array 16 :element-type '(unsigned-byte 8)
                          :initial-element 0)))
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
          (hi (make-array 16 :element-type '(unsigned-byte 8)
                          :initial-element 0))
          (lo (make-array 16 :element-type '(unsigned-byte 8)
                          :initial-element 0)))
      ;; Bits 0..3: guaranteed-visible lead bytes (C0..FF)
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
      ;; Bits 4..7: free continuation-byte classes (80..BF)
      ;;   #x10: #x82          (E3 82)
      ;;   #x20: #x97, #x98    (E3 82 Cn holes U+3097..3098)
      ;;   #x40: #x83          (E3 83)
      ;;   #x80: #xA4..#xA7    (F0 9F A4..A7 Emoji)
      (flet ((mark (byte bit)
               (let ((h (ash byte -4))
                     (l (logand byte #xF)))
                 (setf (aref hi h) (logior (aref hi h) bit)
                       (aref lo l) (logior (aref lo l) bit)))))
        (mark #x82 #x10)
        (mark #x97 #x20)
        (mark #x98 #x20)
        (mark #x83 #x40)
        (loop for b from #xA4 to #xA7 do (mark b #x80)))
      (values hi lo)))

  ;; Compile-time proofs against character-classes tables:
  (assert (zerop (logandc2 #x00005BF00F0F1FFC
                           (guaranteed-visible-utf8-lead-mask))))
  ;; E2 80: U+2000..U+203F (all non-WS visible; U+2007/202F visible under POSIX)
  (loop for cp from #x2000 to #x203F
        unless (unicode-whitespace-code-p cp)
        do (assert (unicode-visible-code-p cp)))
  ;; E2 94..AB: U+2500..U+2AFF (all visible, no WS)
  (loop for cp from #x2500 to #x2AFF
        do (assert (and (not (unicode-whitespace-code-p cp))
                        (unicode-visible-code-p cp))))
  ;; E3 80..83: U+3000..U+30FF (all visible except U+3000 WS and
  ;; U+3040/3097/3098)
  (loop for cp from #x3001 to #x30FF
        unless (or (= cp #x3040) (= cp #x3097) (= cp #x3098))
        do (assert (and (not (unicode-whitespace-code-p cp))
                        (unicode-visible-code-p cp))))
  ;; F0 9F 8C..9A (U+1F300..U+1F6BF) & F0 9F A4..A7 (U+1F900..U+1F9FF)
  (loop for cp from #x1F300 to #x1F6BF
        do (assert (and (not (unicode-whitespace-code-p cp))
                        (unicode-visible-code-p cp))))
  (loop for cp from #x1F900 to #x1F9FF
        do (assert (and (not (unicode-whitespace-code-p cp))
                        (unicode-visible-code-p cp)))))

(declaim (type (simple-array (unsigned-byte 8) (16))
               +vis-hi-bytes+ +vis-lo-bytes+))
(sb-ext:defglobal +vis-hi-bytes+
  #.(nth-value 0 (%make-utf8-vis-lut16)))
(sb-ext:defglobal +vis-lo-bytes+
  #.(nth-value 1 (%make-utf8-vis-lut16)))

#+wc-avx2
(progn
  (declaim (type u8.32 +v32-ws-hi-lut+ +v32-ws-lo-lut+
                 +v32-ws-posix-hi-lut+ +v32-ws-posix-lo-lut+
                 +v32-vis-hi-lut+ +v32-vis-lo-lut+
                 +v32-v0f+ +v32-vc2+ +v32-ve1+ +v32-ve2+ +v32-ve3+
                 +v32-v0+ +v32-v9+ +v32-v4+ +v32-v10+ +v32-v32+
                 +v32-va0+ +v32-v8c+ +v32-v0e+ +v32-v94+ +v32-v17+))
  (define-symbol-macro +v32-ws-hi-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 nil)))
        `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
  (define-symbol-macro +v32-ws-lo-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 nil)))
        `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
  (define-symbol-macro +v32-ws-posix-hi-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 t)))
        `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
  (define-symbol-macro +v32-ws-posix-lo-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 t)))
        `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
  (define-symbol-macro +v32-vis-hi-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 0 (%make-utf8-vis-lut16)))
        `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
  (define-symbol-macro +v32-vis-lo-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 1 (%make-utf8-vis-lut16)))
        `(avx2:u8.32! (sb-ext:%make-simd-pack-256-ub64 ,lo ,hi ,lo ,hi))))
  (define-symbol-macro +v32-v0f+ (u8.32 #x0F))
  (define-symbol-macro +v32-vc2+ (u8.32 #xC2))
  (define-symbol-macro +v32-ve1+ (u8.32 #xE1))
  (define-symbol-macro +v32-ve2+ (u8.32 #xE2))
  (define-symbol-macro +v32-ve3+ (u8.32 #xE3))
  (define-symbol-macro +v32-v0+  (u8.32 0))
  (define-symbol-macro +v32-v9+  (u8.32 9))
  (define-symbol-macro +v32-v4+  (u8.32 4))
  (define-symbol-macro +v32-v10+ (u8.32 #x0A))
  (define-symbol-macro +v32-v32+ (u8.32 32))
  (define-symbol-macro +v32-va0+ (u8.32 #xA0))
  (define-symbol-macro +v32-v8c+ (u8.32 #x8C))
  (define-symbol-macro +v32-v0e+ (u8.32 #x0E))
  (define-symbol-macro +v32-v94+ (u8.32 #x94))
  (define-symbol-macro +v32-v17+ (u8.32 #x17)))

#+wc-avx512
(progn
  (declaim (type avx512bw:u8.64
                 +utf8-ws-hi-lut+ +utf8-ws-lo-lut+
                 +utf8-ws-posix-hi-lut+ +utf8-ws-posix-lo-lut+
                 +utf8-vis-hi-lut+ +utf8-vis-lo-lut+
                 +utf8-v7f+ +utf8-v8f+ +utf8-v9f+ +utf8-vbf+
                 +utf8-vc1+ +utf8-vdf+ +utf8-vef+ +utf8-vf4+
                 +utf8-ve0+ +utf8-ved+ +utf8-vf0+
                 +utf8-v0f+ +utf8-vc2+ +utf8-ve1+ +utf8-ve2+ +utf8-ve3+
                 +utf8-v00+ +utf8-v01+ +utf8-v02+ +utf8-v0c+ +utf8-v10+
                 +utf8-v20+ +utf8-v30+ +utf8-v40+ +utf8-v80+
                 +utf8-va0+ +utf8-v8c+ +utf8-v0e+ +utf8-v94+ +utf8-v17+))
  (define-symbol-macro +utf8-ws-hi-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 nil)))
        `(avx512bw:u8.64!
          (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo
                                           ,hi))))
  (define-symbol-macro +utf8-ws-lo-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 nil)))
        `(avx512bw:u8.64!
          (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo
                                           ,hi))))
  (define-symbol-macro +utf8-ws-posix-hi-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 0 (%make-utf8-ws-lut16 t)))
        `(avx512bw:u8.64!
          (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo
                                           ,hi))))
  (define-symbol-macro +utf8-ws-posix-lo-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 1 (%make-utf8-ws-lut16 t)))
        `(avx512bw:u8.64!
          (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo
                                           ,hi))))
  (define-symbol-macro +utf8-vis-hi-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 0 (%make-utf8-vis-lut16)))
        `(avx512bw:u8.64!
          (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo
                                           ,hi))))
  (define-symbol-macro +utf8-vis-lo-lut+
    #.(multiple-value-bind (lo hi)
          (%pack-lut16-ub64 (nth-value 1 (%make-utf8-vis-lut16)))
        `(avx512bw:u8.64!
          (sb-ext:%make-simd-pack-512-ub64 ,lo ,hi ,lo ,hi ,lo ,hi ,lo
                                           ,hi))))
  (define-symbol-macro +utf8-v0f+ (avx512bw:u8.64 #x0F))
  (define-symbol-macro +utf8-vc2+ (avx512bw:u8.64 #xC2))
  (define-symbol-macro +utf8-ve1+ (avx512bw:u8.64 #xE1))
  (define-symbol-macro +utf8-ve2+ (avx512bw:u8.64 #xE2))
  (define-symbol-macro +utf8-ve3+ (avx512bw:u8.64 #xE3))
  (define-symbol-macro +utf8-v00+ (avx512bw:u8.64 #x00))
  (define-symbol-macro +utf8-v01+ (avx512bw:u8.64 #x01))
  (define-symbol-macro +utf8-v02+ (avx512bw:u8.64 #x02))
  (define-symbol-macro +utf8-v0c+ (avx512bw:u8.64 #x0C))
  (define-symbol-macro +utf8-v10+ (avx512bw:u8.64 #x10))
  (define-symbol-macro +utf8-v20+ (avx512bw:u8.64 #x20))
  (define-symbol-macro +utf8-v30+ (avx512bw:u8.64 #x30))
  (define-symbol-macro +utf8-v40+ (avx512bw:u8.64 #x40))
  (define-symbol-macro +utf8-v80+ (avx512bw:u8.64 #x80))
  (define-symbol-macro +utf8-va0+ (avx512bw:u8.64 #xA0))
  (define-symbol-macro +utf8-v8c+ (avx512bw:u8.64 #x8C))
  (define-symbol-macro +utf8-v0e+ (avx512bw:u8.64 #x0E))
  (define-symbol-macro +utf8-v94+ (avx512bw:u8.64 #x94))
  (define-symbol-macro +utf8-v17+ (avx512bw:u8.64 #x17)))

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
  "Return T if non-ASCII code point CP is visible (word-forming) under UTF-8
wc."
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
                                           (aref +vis-lo-bytes+
                                                 (logand byte #xF))
                                           #x0F)))))
             (cond
               ((<= byte #xDF)
                (when (= byte #xC2) (setf extra (logior extra (ash 1 10))))
                (when guar (setf extra (logior extra (ash 1 18)))))
               ((<= byte #xEF)
                (case byte
                  (#xE1 (setf extra (logior extra (ash 1 11))))
                  (#xE2 (setf extra (logior extra (ash 1 12))))
                  (#xE3 (setf extra (logior extra (ash 1 13)))))
                (when guar (setf extra (logior extra (ash 1 19))))))))
          ((logbitp 4 next-utf8-state)
           (when (and (logbitp 11 prev-word-state) (= byte #x9A))
             (setf extra (logior extra (ash 1 14))))
           (when (logbitp 12 prev-word-state)
             (cond
               ((= byte #x80)
                (setf extra (logior extra (ash 1 15) (ash 1 20))))
               ((= byte #x81) (setf extra (logior extra (ash 1 16))))
               ((<= #x94 byte #xAB) (setf extra (logior extra (ash 1 20))))))
           (when (logbitp 13 prev-word-state)
             (case byte
               (#x80 (setf extra (logior extra (ash 1 14) (ash 1 20))))
               (#x81 (setf extra (logior extra (ash 1 17))))
               (#x82 (setf extra (logior extra (ash 1 21))))
               (#x83 (setf extra (logior extra (ash 1 20))))))
           (when (logbitp 19 prev-word-state)
             (setf extra (logior extra (ash 1 20)))))
          ((logbitp 8 next-utf8-state)
           (when (and (logbitp 6 prev-word-state) (= byte #x9F))
             (setf extra (logior extra (ash 1 22)))))
          ((logbitp 9 next-utf8-state)
           (when (and (logbitp 22 prev-word-state)
                      (or (<= #x8C byte #x9A) (<= #xA4 byte #xA7)))
             (setf extra (logior extra (ash 1 23))))))
        (the (unsigned-byte 24) (logior next-utf8-state extra)))))

;; These build parts of the form that UTF8-WORD-CLASSIFY-BITS expands into.
;; The bindings refer to WS-FULL, the state carried in from the last word, and
;; to the variables that the bindings before them have made.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %shift-in (width expr bit)
    "EXPR moved up one lane within WIDTH bits, with bit BIT of WS-FULL as
lane 0."
    (declare (optimize (speed 1)))
    `(the (unsigned-byte ,width)
          (logior (logand (ash ,expr 1) ,(1- (ash 1 width)))
                  (ldb (byte 1 ,bit) ws-full))))

  (defun %classify-leads (width m-80-9f m-c2 m-e1 m-e2 m-e3 m-f0 guar-lead
                          t-a0)
    "The bindings for the lead byte masks and the bytes that follow them."
    (declare (optimize (speed 1)))
    `((mc2 ,m-c2) (me1 ,m-e1) (me2 ,m-e2) (me3 ,m-e3)
      (mf0 ,m-f0)
      (gl ,guar-lead)
      (sh-c2 ,(%shift-in width 'mc2 10))
      (c1-ctrl (logand sh-c2 ,m-80-9f))
      (ws2 (logand sh-c2 ,t-a0))
      (sh-e1 ,(%shift-in width 'me1 11))
      (sh-e2 ,(%shift-in width 'me2 12))
      (sh-e3 ,(%shift-in width 'me3 13))))

  (defun %classify-second-bytes (t-9a t-80 t-81 t-82 t-83)
    "The bindings for the second bytes of the characters after E1, E2, E3."
    (declare (optimize (speed 1)))
    `((s-e1-9a (logand sh-e1 ,t-9a))
      (s-e2-80 (logand sh-e2 ,t-80))
      (s-e2-81 (logand sh-e2 ,t-81))
      (s-e3-80 (logand sh-e3 ,t-80))
      (s-e3-81 (logand sh-e3 ,t-81))
      (s-e3-82 (logand sh-e3 ,t-82))
      (s-e3-83 (logand sh-e3 ,t-83))
      (s-want80 (logior s-e1-9a s-e3-80))))

  (defun %classify-ws3 (width t-80 t-e280-b3 t-e281-b3)
    "The mask of the ends of the 3 byte white space characters."
    (declare (optimize (speed 1)))
    `(logand end3
             (logior
              (logand ,(%shift-in width 's-want80 14) ,t-80)
              (logand ,(%shift-in width 's-e2-80 15) ,t-e280-b3)
              (logand ,(%shift-in width 's-e2-81 16) ,t-e281-b3))))

  (defun %classify-guards (width m-lead2 m-lead3 m-e2-safe t-80 t-97-98)
    "The bindings for the guard masks of the 2 and 3 byte characters."
    (declare (optimize (speed 1)))
    `((g2 (logand gl ,m-lead2))
      (guar2 (logand ,(%shift-in width 'g2 18) end2))
      (g3-1 (logand gl ,m-lead3))
      (g3-2 (logior (logand ,(%shift-in width 'g3-1 19) ok3-2nd)
                    s-e2-80 s-e3-80 s-e3-83
                    (logand sh-e2 ,m-e2-safe)))
      (guar3 (logior (logand ,(%shift-in width 'g3-2 20) end3)
                     (logandc2 (logand ,(%shift-in width 's-e3-81 17) end3)
                               ,t-80)
                     (logandc2 (logand ,(%shift-in width 's-e3-82 21) end3)
                               ,t-97-98)))))

  (defun %classify-emoji (width t-9f m-emoji-b2)
    "The bindings for the guard masks of the 4 byte characters."
    (declare (optimize (speed 1)))
    `((sh-f0 ,(%shift-in width 'mf0 6))
      (s-f0-9f (logand sh-f0 ,t-9f))
      (g4-3 (logand ,(%shift-in width 's-f0-9f 22) ,m-emoji-b2))
      (guar4 (logand ,(%shift-in width 'g4-3 23) end4))
      (guar-end (logior guar2 guar3 guar4))))

  (defun %classify-next-state (width)
    "The state to carry into the next word, made from the top lanes."
    (declare (optimize (speed 1)))
    `(the (unsigned-byte 24)
          (logior utf8-next
                  ,@(loop for name in '(mc2 me1 me2 me3 s-want80 s-e2-80
                                        s-e2-81 s-e3-81 g2 g3-1 g3-2 s-e3-82
                                        s-f0-9f g4-3)
                          for bit from 10
                          collect `(ash (ldb (byte 1 ,(1- width)) ,name)
                                        ,bit))))))

(defmacro utf8-word-classify-bits
    (width m-ascii m-cont m-lead2 m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4
     m-80-9f m-80-8f m-c2 m-e1 m-e2 m-e3
     t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0 t-9f
     t-82 t-83 t-97-98 m-e2-safe m-emoji-b2
     guar-lead word-state)
  (declare (optimize (speed 1)))
  `(let ((ws-full (the (unsigned-byte 24) ,word-state)))
     (multiple-value-bind (end1 end2 end3 end4 valid-end utf8-next
                                ok3-2nd ok4-2nd ok4-3rd)
         (swar:utf8-validate-bits ,width ,m-ascii ,m-cont ,m-lead2 ,m-lead3
                                  ,m-lead4 ,m-e0 ,m-ed ,m-f0 ,m-f4
                                  ,m-80-9f ,m-80-8f (logand ws-full #x3FF))
       (declare (ignore ok4-2nd ok4-3rd))
       (let* (,@(%classify-leads width m-80-9f m-c2 m-e1 m-e2 m-e3 m-f0
                                 guar-lead t-a0)
              ,@(%classify-second-bytes t-9a t-80 t-81 t-82 t-83)
              (ws3 ,(%classify-ws3 width t-80 t-e280-b3 t-e281-b3))
              ,@(%classify-guards width m-lead2 m-lead3 m-e2-safe t-80
                                  t-97-98)
              ,@(%classify-emoji width t-9f m-emoji-b2)
              (next-word-state ,(%classify-next-state width)))
         (declare (type (unsigned-byte ,width)
                        mc2 me1 me2 me3 mf0 gl sh-c2 c1-ctrl ws2
                        sh-e1 sh-e2 sh-e3 s-e1-9a s-e2-80 s-e2-81
                        s-e3-80 s-e3-81 s-e3-82 s-e3-83 s-want80 ws3
                        g2 guar2 g3-1 g3-2 guar3 sh-f0 s-f0-9f g4-3
                        guar4 guar-end))
         (values end1 end2 end3 end4 valid-end ws2 ws3 c1-ctrl guar-end
                 next-word-state)))))

(declaim (notinline tier2-filter-32)
         (ftype (function ((unsigned-byte 60) fixnum
                           (unsigned-byte 32) (unsigned-byte 32)
                           (unsigned-byte 32) boolean)
                          (values (unsigned-byte 32) &optional))
                tier2-filter-32))
(defun tier2-filter-32
    (sap-addr base-pos needs-32 end2-32 end3-32 posixly-correct)
  "Return the 32-bit mask of lanes in NEEDS-32 that are NOT visible."
  (declare (type (unsigned-byte 60) sap-addr)
           (type fixnum base-pos)
           (type (unsigned-byte 32) needs-32 end2-32 end3-32)
           (type boolean posixly-correct)
           (optimize (speed 3) (safety 1)))
  (loop with sap of-type sb-sys:system-area-pointer = (sb-sys:int-sap sap-addr)
        with m of-type (unsigned-byte 32) = needs-32
        with clear of-type (unsigned-byte 32) = 0
        until (zerop m)
        for lsb of-type (unsigned-byte 32) = (the (unsigned-byte 32)
                                                  (logand m (- m)))
        for bit of-type (integer 0 32) = (ftzcnt m)
        for pos of-type fixnum = (+ base-pos bit)
        for cp of-type (mod 1114112) =
          (cond
            ((not (zerop (logand lsb end2-32))) (decode-utf8-cp sap pos 2))
            ((not (zerop (logand lsb end3-32))) (decode-utf8-cp sap pos 3))
            (t (decode-utf8-cp sap pos 4)))
        do (unless (unicode-word-visible-code-p cp posixly-correct)
             (setf clear (logior clear lsb)))
           (setf m (logxor m lsb))
        finally (return clear)))

(defmacro tier2-filter-vis-32! (sap i needs-check vis end2 end3 posixly-p)
  `(setf ,vis
         (logandc2 ,vis
                   (tier2-filter-32 (ldb (byte 60 0) (sb-sys:sap-int ,sap))
                                    ,i ,needs-check ,end2 ,end3 ,posixly-p))))

(defmacro tier2-filter-vis-64! (sap i needs-check vis end2 end3 posixly-p)
  (let ((lo (gensym "LO"))
        (hi (gensym "HI"))
        (addr (gensym "ADDR")))
    `(let ((,lo (ldb (byte 32 0) ,needs-check))
           (,hi (ldb (byte 32 32) ,needs-check))
           (,addr (ldb (byte 60 0) (sb-sys:sap-int ,sap))))
       (declare (type (unsigned-byte 32) ,lo ,hi)
                (type (unsigned-byte 60) ,addr))
       (unless (zerop ,lo)
         (setf ,vis
               (logandc2 ,vis
                         (tier2-filter-32 ,addr ,i ,lo
                                          (ldb (byte 32 0) ,end2)
                                          (ldb (byte 32 0) ,end3)
                                          ,posixly-p))))
       (unless (zerop ,hi)
         (setf ,vis
               (logandc2 ,vis
                         (ash (the (unsigned-byte 64)
                                   (tier2-filter-32 ,addr (+ ,i 32) ,hi
                                                    (ldb (byte 32 32) ,end2)
                                                    (ldb (byte 32 32) ,end3)
                                                    ,posixly-p))
                              32)))))))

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
                                      (unicode-word-visible-code-p
                                       cp ,posixly-p))))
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

(defmacro sh1-80 (mask carry-bit)
  `(logior (ldb (byte 64 0) (ash (the (unsigned-byte 64) ,mask) 8))
           (the (unsigned-byte 64) (ash (the bit ,carry-bit) 7))))

(defmacro tier2-filter-vis-swar! (sap i needs-check vis end2 end3 posixly-p)
  (let ((clr (gensym "CLR"))
        (k (gensym "K")))
    `(let ((,clr (tier2-filter-32 (ldb (byte 60 0) (sb-sys:sap-int ,sap))
                                  ,i
                                  (swar:pack-msb-bits-8 ,needs-check)
                                  (swar:pack-msb-bits-8 ,end2)
                                  (swar:pack-msb-bits-8 ,end3)
                                  ,posixly-p)))
       (declare (type (unsigned-byte 32) ,clr))
       (loop until (zerop ,clr)
             for ,k of-type (integer 0 8) = (ftzcnt ,clr)
             do (setf ,vis (logandc2 ,vis
                                     (the (unsigned-byte 64)
                                          (ash #x80 (the (integer 0 56)
                                                         (ash ,k 3)))))
                      ,clr (logand ,clr (1- ,clr)))))))

(defmacro %swar-c1-bytes (c hi lo sh-c2 posixly-correct c1-ctrl ws2)
  "Look at the bytes after C2, in SH-C2.  Sets C1-CTRL to the C1 controls
and, unless POSIXLY-CORRECT, WS2 to the no-break spaces."
  `(unless (zerop ,sh-c2)
     (setf ,c1-ctrl
           (logand ,sh-c2
                   (logandc2
                    ,hi (swar:gen-ge-hi-mask ,lo ,hi #xA0))))
     (unless ,posixly-correct
       (setf ,ws2
             (logand ,sh-c2 (swar:gen-eq-mask ,c #xA0))))))

(defmacro %swar-two-byte-stage
    (c hi lo m-lead2 m-cont word-state posixly-correct end2 guar2 c1-ctrl ws2
      next-ws)
  "Classify the 2 byte characters of the word C, whose low and high bits
are in LO and HI.  Sets END2, GUAR2, C1-CTRL and WS2, and adds to NEXT-WS."
  `(unless (and (zerop ,m-lead2)
                (zerop (logand ,word-state #x040401)))
     (let* ((e2 (logand ,m-cont
                        (sh1-80 ,m-lead2
                                (ldb (byte 1 0) ,word-state))))
            (m-c2 (logandc2 ,m-lead2
                            (swar:gen-ge-hi-mask ,lo ,hi #xC3)))
            (sh-c2 (sh1-80 m-c2 (ldb (byte 1 10) ,word-state)))
            (g2 (logior
                 (logandc2 ,m-lead2
                           (swar:gen-ge-hi-mask ,lo ,hi #xCD))
                 (logandc2
                  (logand ,m-lead2
                          (swar:gen-ge-hi-mask ,lo ,hi #xD0))
                  (ldb (byte 64 0) (ash ,c 5))))))
       (declare (type (unsigned-byte 64) e2 m-c2 sh-c2 g2))
       (setf ,end2 e2
             ,guar2 (logand e2 (sh1-80 g2 (ldb (byte 1 18)
                                              ,word-state)))
             ,next-ws (logior ,next-ws
                             (ash ,m-lead2 -63)
                             (ash (ash m-c2 -63) 10)
                             (ash (ash g2 -63) 18)))
       (%swar-c1-bytes ,c ,hi ,lo sh-c2 ,posixly-correct
         ,c1-ctrl ,ws2))))

(defmacro %swar-split-e0-e3 (c m-e0-e3 m-e0 m-e1 m-e2 m-e3)
  "Sort the lead bytes E0 to E3 of the word C, in M-E0-E3, into M-E0, M-E1,
M-E2 and M-E3."
  `(unless (zerop ,m-e0-e3)
     (let* ((b0 (logand (ldb (byte 64 0) (ash ,c 7))
                        #x8080808080808080))
            (b1 (logand (ldb (byte 64 0) (ash ,c 6))
                        #x8080808080808080))
            (e01 (logandc2 ,m-e0-e3 b1))
            (e23 (logand   ,m-e0-e3 b1)))
       (setf ,m-e0 (logandc2 e01 b0)
             ,m-e1 (logand   e01 b0)
             ,m-e2 (logandc2 e23 b0)
             ,m-e3 (logand   e23 b0)))))

(defmacro %swar-second-of-three (hi lo sh-l3 sh-e0 sh-ed m-cont)
  "The mask of the valid second bytes of 3 byte characters.  SH-L3, SH-E0
and SH-ED are the masks of the bytes that follow a lead, E0 or ED."
  `(if (and (zerop ,sh-e0) (zerop ,sh-ed))
       (logand ,sh-l3 ,m-cont)
       (let* ((m809f (logandc2
                      ,hi (swar:gen-ge-hi-mask
                          ,lo ,hi #xA0)))
              (sh-plain (logandc2 ,sh-l3
                                  (logior ,sh-e0
                                          ,sh-ed)))
              (m-a0-bf (logandc2 ,m-cont m809f)))
         (logior (logand ,sh-e0 m-a0-bf)
                 (logand ,sh-ed m809f)
                 (logand sh-plain ,m-cont)))))

(defmacro %swar-e2-second (hi lo sh-e2 t-80 s-e2-80 s-e2-81 g3-2)
  "Look at the second bytes after E2, in SH-E2.  Sets S-E2-80 and S-E2-81
and adds the visible ones to G3-2."
  `(unless (zerop ,sh-e2)
     (let ((t-81 (logandc2 (swar:gen-ge-hi-mask ,lo ,hi
                                                #x81)
                           (swar:gen-ge-hi-mask
                            ,lo ,hi #x82)))
           (m-e2-safe (logandc2 (swar:gen-ge-hi-mask
                                 ,lo ,hi #x94)
                                (swar:gen-ge-hi-mask
                                 ,lo ,hi #xAC))))
       (setf ,s-e2-80 (logand ,sh-e2 ,t-80)
             ,s-e2-81 (logand ,sh-e2 t-81)
             ,g3-2    (logior ,g3-2 ,s-e2-80
                             (logand ,sh-e2
                                     m-e2-safe))))))

(defmacro %swar-e3-second
    (c hi lo sh-e3 s-want80 s-e3-81 s-e3-82 s-e3-83 g3-2)
  "Look at the second bytes after E3, in SH-E3.  Sets the S-E3 masks and
adds to S-WANT80 and G3-2."
  `(unless (zerop ,sh-e3)
     ;; 10-op bit-0/bit-1 split of E3 80..83
     (let* ((e3-80-83 (logand
                       ,sh-e3
                       (logandc2
                        ,hi (swar:gen-ge-hi-mask
                            ,lo ,hi #x84))))
            (b0 (logand (ldb (byte 64 0) (ash ,c 7))
                        #x8080808080808080))
            (b1 (logand (ldb (byte 64 0) (ash ,c 6))
                        #x8080808080808080))
            (k01 (logandc2 e3-80-83 b1))
            (k23 (logand   e3-80-83 b1))
            (se380 (logandc2 k01 b0))
            (se383 (logand   k23 b0)))
       (setf ,s-want80 (logior ,s-want80 se380)
             ,s-e3-81  (logand k01 b0)
             ,s-e3-82  (logandc2 k23 b0)
             ,s-e3-83  se383
             ,g3-2     (logior ,g3-2 se380 ,s-e3-83)))))

(defmacro %swar-after-e280 (c hi lo sh-e280 posixly-correct w3)
  "Add to W3 the third bytes after E2 80, in SH-E280, that make white
space."
  `(unless (zerop ,sh-e280)
     (let* ((t808a (logandc2 ,hi
                             (swar:gen-ge-hi-mask
                              ,lo ,hi #x8B)))
            (ta8a9 (logandc2 (swar:gen-ge-hi-mask
                              ,lo ,hi #xA8)
                             (swar:gen-ge-hi-mask
                              ,lo ,hi #xAA)))
            (b3 (if ,posixly-correct
                    (logior (logandc2
                             t808a
                             (swar:gen-eq-mask
                              ,c #x87))
                            ta8a9)
                    (logior t808a ta8a9
                            (swar:gen-eq-mask
                             ,c #xAF)))))
       (setf ,w3 (logior ,w3 (logand ,sh-e280 b3))))))

(defmacro %swar-after-e281 (c hi lo sh-e281 posixly-correct w3)
  "Add to W3 the third bytes after E2 81, in SH-E281, that make white
space."
  `(unless (zerop ,sh-e281)
     (let ((t-9f (logandc2
                  (swar:gen-ge-hi-mask ,lo ,hi #x9F)
                  (swar:gen-ge-hi-mask ,lo ,hi
                                       #xA0)))
           (t-a0 (if ,posixly-correct 0
                     (swar:gen-eq-mask ,c #xA0))))
       (setf ,w3
             (logior ,w3
                     (logand ,sh-e281
                             (logior t-9f
                                     t-a0)))))))

(defmacro %swar-third-bytes
    (c hi lo word-state posixly-correct e3 t-80 s-want80 s-e2-80 s-e2-81
      s-e3-81 s-e3-82 ws3 guar3)
  "Look at the third bytes of the 3 byte characters that end in E3.  Sets
WS3 and adds to GUAR3."
  `(let ((sh-e280 (sh1-80 ,s-e2-80  (ldb (byte 1 15)
                                        ,word-state)))
         (sh-e281 (sh1-80 ,s-e2-81  (ldb (byte 1 16)
                                        ,word-state)))
         (sh-e381 (sh1-80 ,s-e3-81  (ldb (byte 1 17)
                                        ,word-state)))
         (sh-e382 (sh1-80 ,s-e3-82  (ldb (byte 1 21)
                                        ,word-state)))
         (w3 (logand (sh1-80 ,s-want80
                             (ldb (byte 1 14)
                                  ,word-state))
                     ,t-80)))
     (declare (type (unsigned-byte 64)
                    sh-e280 sh-e281 sh-e381 sh-e382
                    w3))
     (%swar-after-e280 ,c ,hi ,lo sh-e280
       ,posixly-correct w3)
     (%swar-after-e281 ,c ,hi ,lo sh-e281
       ,posixly-correct w3)
     (setf ,ws3 (logand ,e3 w3))
     (unless (zerop sh-e381)
       (setf ,guar3
             (logior ,guar3
                     (logandc2 (logand ,e3 sh-e381)
                               ,t-80))))
     (unless (zerop sh-e382)
       (let ((t9798 (logandc2
                     (swar:gen-ge-hi-mask ,lo ,hi #x97)
                     (swar:gen-ge-hi-mask ,lo ,hi
                                          #x99))))
         (setf ,guar3
               (logior ,guar3
                       (logandc2
                        (logand ,e3 sh-e382)
                        t9798)))))))

(defmacro %swar-e-prefixes
    (c hi lo word-state posixly-correct m-e1 m-e2 m-e3 e3 s-want80 s-e2-80
      s-e2-81 s-e3-81 s-e3-82 g3-2 ws3 guar3)
  "Handle the characters that start with E1, E2 or E3, which can be white
space.  Sets the S masks, WS3 and GUAR3, and adds to G3-2."
  `(unless (and (zerop ,m-e1) (zerop ,m-e2) (zerop ,m-e3)
                (zerop (logand ,word-state #x23F800)))
     (let* ((t-80 (logandc2
                   ,hi (swar:gen-ge-hi-mask ,lo ,hi #x81)))
            (sh-e1 (sh1-80 ,m-e1
                           (ldb (byte 1 11) ,word-state)))
            (sh-e2 (sh1-80 ,m-e2
                           (ldb (byte 1 12) ,word-state)))
            (sh-e3 (sh1-80 ,m-e3
                           (ldb (byte 1 13) ,word-state)))
            (s-e3-83 0))
       (declare (type (unsigned-byte 64) t-80 sh-e1 sh-e2
                      sh-e3 s-e3-83))
       (unless (zerop sh-e1)
         (setf ,s-want80 (logior ,s-want80
                                (logand sh-e1
                                        (swar:gen-eq-mask
                                         ,c #x9A)))))
       (%swar-e2-second ,hi ,lo sh-e2 t-80 ,s-e2-80
         ,s-e2-81 ,g3-2)
       (%swar-e3-second ,c ,hi ,lo sh-e3 ,s-want80 ,s-e3-81
         ,s-e3-82 s-e3-83 ,g3-2)
       (%swar-third-bytes ,c ,hi ,lo ,word-state
         ,posixly-correct ,e3 t-80 ,s-want80 ,s-e2-80
         ,s-e2-81 ,s-e3-81 ,s-e3-82 ,ws3 ,guar3))))

(defmacro %swar-save-three-byte
    (word-state end3 guar3 next-ws e3 m-lead3 m-e0 m-ed ok3-2nd m-e1 m-e2
      m-e3 s-want80 s-e2-80 s-e2-81 s-e3-81 s-e3-82 g3-1 g3-2)
  "Set END3, add to GUAR3, and add to NEXT-WS what the next word has to
know about the 3 byte characters."
  `(setf ,end3 ,e3
         ,guar3 (logior
                ,guar3
                (logand ,e3 (sh1-80
                            ,g3-2 (ldb (byte 1 20)
                                      ,word-state))))
         ,next-ws (logior ,next-ws
                         (ash (ash ,m-lead3 -63) 1)
                         (ash (ash ,m-e0 -63) 2)
                         (ash (ash ,m-ed -63) 3)
                         (ash (ash ,ok3-2nd -63) 4)
                         (ash (ash ,m-e1 -63) 11)
                         (ash (ash ,m-e2 -63) 12)
                         (ash (ash ,m-e3 -63) 13)
                         (ash (ash ,s-want80 -63) 14)
                         (ash (ash ,s-e2-80 -63) 15)
                         (ash (ash ,s-e2-81 -63) 16)
                         (ash (ash ,s-e3-81 -63) 17)
                         (ash (ash ,g3-1 -63) 19)
                         (ash (ash ,g3-2 -63) 20)
                         (ash (ash ,s-e3-82 -63) 21))))

(defmacro %swar-three-byte-stage
    (c hi lo m-lead3 m-cont word-state posixly-correct end3 guar3 ws3 next-ws)
  "Classify the 3 byte characters of the word C.  Sets END3, GUAR3 and WS3,
and adds to NEXT-WS."
  `(unless (and (zerop ,m-lead3)
                (zerop (logand ,word-state #x3BF81E)))
     (let* ((m-ge-e4 (swar:gen-ge-hi-mask ,lo ,hi #xE4))
            (m-e0-e3 (logandc2 ,m-lead3 m-ge-e4))
            (m-e0 0) (m-e1 0) (m-e2 0) (m-e3 0)
            (m-ed (if (zerop ,m-lead3) 0
                      (swar:gen-eq-mask ,c #xED))))
       (declare (type (unsigned-byte 64)
                      m-ge-e4 m-e0-e3 m-e0 m-e1 m-e2 m-e3
                      m-ed))
       (%swar-split-e0-e3 ,c m-e0-e3 m-e0 m-e1 m-e2 m-e3)
       (let* ((sh-l3 (sh1-80 ,m-lead3
                             (ldb (byte 1 1) ,word-state)))
              (sh-e0 (sh1-80 m-e0 (ldb (byte 1 2) ,word-state)))
              (sh-ed (sh1-80 m-ed (ldb (byte 1 3) ,word-state)))
              (ok3-2nd
                (%swar-second-of-three ,hi ,lo sh-l3 sh-e0
                  sh-ed ,m-cont))
              (e3 (logand ,m-cont
                          (sh1-80 ok3-2nd (ldb (byte 1 4)
                                               ,word-state))))
              (g3-1 (if (zerop ,m-lead3)
                        0
                        (logandc2
                         (logandc2 (logand ,m-lead3 m-ge-e4)
                                   (swar:gen-ge-hi-mask ,lo ,hi
                                                        #xEF))
                         (logior m-ed
                                 (swar:gen-eq-mask ,c #xEA)))))
              (g3-2 (logand ok3-2nd
                            (sh1-80 g3-1 (ldb (byte 1 19)
                                              ,word-state))))
              (s-want80 0) (s-e2-80 0) (s-e2-81 0)
              (s-e3-81 0) (s-e3-82 0))
         (declare (type (unsigned-byte 64)
                        sh-l3 sh-e0 sh-ed ok3-2nd e3 g3-1 g3-2
                        s-want80 s-e2-80 s-e2-81 s-e3-81
                        s-e3-82))
         ;; E1/E2/E3 prefix + Kana/Symbol/WS3 (gated)
         (%swar-e-prefixes ,c ,hi ,lo ,word-state ,posixly-correct
           m-e1 m-e2 m-e3 e3 s-want80 s-e2-80 s-e2-81 s-e3-81
           s-e3-82 g3-2 ,ws3 ,guar3)
         (%swar-save-three-byte ,word-state ,end3 ,guar3 ,next-ws
           e3 ,m-lead3 m-e0 m-ed ok3-2nd m-e1 m-e2 m-e3
           s-want80 s-e2-80 s-e2-81 s-e3-81 s-e3-82 g3-1 g3-2)))))

(defmacro %swar-emoji-second (hi lo sh-f09f)
  "The mask of the second bytes that follow F0 9F in visible symbols."
  `(if (zerop ,sh-f09f)
       0
       (logior
        (logandc2 (swar:gen-ge-hi-mask ,lo ,hi
                                       #x8C)
                  (swar:gen-ge-hi-mask ,lo ,hi
                                       #x9B))
        (logandc2 (swar:gen-ge-hi-mask ,lo ,hi
                                       #xA4)
                  (swar:gen-ge-hi-mask
                   ,lo ,hi #xA8)))))

(defmacro %swar-four-byte-stage
    (hi lo m-ge-f0 m-cont word-state end4 guar4 next-ws)
  "Classify the 4 byte characters.  Sets END4 and GUAR4, and adds to
NEXT-WS."
  `(unless (and (zerop ,m-ge-f0)
                (zerop (logand ,word-state #xC003E0)))
     (let* ((m-ge-f5 (swar:gen-ge-hi-mask ,lo ,hi #xF5))
            (l4 (logxor ,m-ge-f0 m-ge-f5))
            (f0 (logandc2 l4 (swar:gen-ge-hi-mask ,lo ,hi #xF1)))
            (f4 (logand   l4 (swar:gen-ge-hi-mask ,lo ,hi #xF4)))
            (sh-l4 (sh1-80 l4 (ldb (byte 1 5) ,word-state)))
            (sh-f0 (sh1-80 f0 (ldb (byte 1 6) ,word-state)))
            (sh-f4 (sh1-80 f4 (ldb (byte 1 7) ,word-state)))
            (m808f (logandc2 ,hi
                             (swar:gen-ge-hi-mask ,lo ,hi #x90)))
            (m-90-bf (logandc2 ,m-cont m808f))
            (sh-plain (logandc2 sh-l4 (logior sh-f0 sh-f4)))
            (ok2 (logior (logand sh-f0 m-90-bf)
                         (logand sh-f4 m808f)
                         (logand sh-plain ,m-cont)))
            (ok3 (logand ,m-cont
                         (sh1-80 ok2
                                 (ldb (byte 1 8) ,word-state))))
            (e4  (logand ,m-cont
                         (sh1-80 ok3
                                 (ldb (byte 1 9) ,word-state))))
            (t-9f (logandc2 (swar:gen-ge-hi-mask ,lo ,hi #x9F)
                            (swar:gen-ge-hi-mask ,lo ,hi #xA0)))
            (sf09f (logand sh-f0 t-9f))
            (sh-f09f (sh1-80 sf09f
                             (ldb (byte 1 22) ,word-state)))
            (m-eb2 (%swar-emoji-second ,hi ,lo sh-f09f))
            (g4-3 (logand sh-f09f m-eb2)))
       (declare (type (unsigned-byte 64)
                      m-ge-f5 l4 f0 f4 sh-l4 sh-f0 sh-f4
                      m808f m-90-bf sh-plain ok2 ok3 e4
                      t-9f sf09f sh-f09f m-eb2 g4-3))
       (setf ,end4 e4
             ,guar4 (logand e4 (sh1-80 g4-3 (ldb (byte 1 23)
                                                ,word-state)))
             ,next-ws (logior ,next-ws
                             (ash (ash l4 -63) 5)
                             (ash (ash f0 -63) 6)
                             (ash (ash f4 -63) 7)
                             (ash (ash ok2 -63) 8)
                             (ash (ash ok3 -63) 9)
                             (ash (ash sf09f -63) 22)
                             (ash (ash g4-3 -63) 23))))))

(defmacro %swar-count-and-step
    (sap i c hi end2 end3 end4 guar2 guar3 guar4 ws2 ws3 c1-ctrl
      posixly-correct prev-in-word words any-event starts-with-vis chars
      chars-p)
  "Count the characters and words of the word C from the masks that the
stages have set, and step I past it.  CHARS-P says if characters are counted."
  `(progn
     ,@(when chars-p
         `((incf ,chars
                 (swar:fpopcount
                  (logior (logxor ,hi #x8080808080808080)
                          ,end2 ,end3 ,end4)))))
     (let* ((ws-ascii (if (= ,hi #x8080808080808080)
                          0 (swar:gen-white-space-mask ,c)))
            (vis-ascii (if (= ,hi #x8080808080808080)
                           0 (swar:gen-ascii-vis-mask ,c ws-ascii)))
            (ws-all (logior ws-ascii ,ws2 ,ws3))
            (non-ascii-vis
              (logior (logandc2 ,end2 (logior ,ws2 ,c1-ctrl))
                      (logandc2 ,end3 ,ws3)
                      ,end4))
            (needs-check (logandc2 non-ascii-vis
                                   (logior ,guar2 ,guar3 ,guar4)))
            (vis (logior vis-ascii non-ascii-vis)))
       (declare (type (unsigned-byte 64)
                      ws-ascii vis-ascii ws-all
                      non-ascii-vis needs-check vis))
       (unless (zerop needs-check)
         (tier2-filter-vis-swar! ,sap ,i needs-check vis
                                 ,end2 ,end3 ,posixly-correct))
       (step-3state-swar! ws-all vis ,prev-in-word ,words
                          ,any-event ,starts-with-vis))
     (incf ,i 8)))

(defmacro %swar-general-word
    (sap i c hi word-state posixly-correct prev-in-word words any-event
      starts-with-vis chars ascii-streak chars-p)
  "Count the word C, which has bytes over 127 or follows such a word.
CHARS-P says if characters are counted."
  `(let* ((lo (logand ,c #x7F7F7F7F7F7F7F7F))
          (m-ge-c0 (swar:gen-ge-hi-mask lo ,hi #xC0))
          (m-ge-c2 (swar:gen-ge-hi-mask lo ,hi #xC2))
          (m-ge-e0 (swar:gen-ge-hi-mask lo ,hi #xE0))
          (m-cont  (logxor ,hi m-ge-c0))
          (m-lead2 (logxor m-ge-c2 m-ge-e0))
          (m-ge-f0 (swar:gen-ge-hi-mask lo ,hi #xF0))
          (m-lead3 (logxor m-ge-e0 m-ge-f0))
          (end2 0) (guar2 0) (c1-ctrl 0) (ws2 0)
          (end3 0) (guar3 0) (ws3 0)
          (end4 0) (guar4 0)
          (next-ws 0))
     (declare (type (unsigned-byte 64)
                    lo m-ge-c0 m-ge-c2 m-ge-e0 m-cont
                    m-lead2 m-ge-f0 m-lead3
                    end2 guar2 c1-ctrl ws2
                    end3 guar3 ws3 end4 guar4)
              (type (unsigned-byte 24) next-ws))
     (setf ,ascii-streak 0)
     ;; Stage 1: 2-byte + C1 + NBSP (gated)
     (%swar-two-byte-stage ,c ,hi lo m-lead2 m-cont ,word-state
       ,posixly-correct end2 guar2 c1-ctrl ws2 next-ws)
     ;; Stage 2: 3-byte + Kana/Symbol Tier-1 + WS3 (gated)
     (%swar-three-byte-stage ,c ,hi lo m-lead3 m-cont ,word-state
       ,posixly-correct end3 guar3 ws3 next-ws)
     ;; Stage 3: 4-byte + Emoji Tier-1 (gated)
     (%swar-four-byte-stage ,hi lo m-ge-f0 m-cont ,word-state
       end4 guar4 next-ws)
     (setf ,word-state next-ws)
     (%swar-count-and-step ,sap ,i ,c ,hi end2 end3 end4 guar2
       guar3 guar4 ws2 ws3 c1-ctrl ,posixly-correct ,prev-in-word
       ,words ,any-event ,starts-with-vis ,chars ,chars-p)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %unpin-declarations ()
    "Return the declarations that free the NIL and thread registers, if any."
    ;; SBCL builds without these declarations get none.
    (append
     '(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
       (sb-ext:unpin-nil))
     '(#+#.(cl:if (cl:find-symbol "UNPIN-THREAD" "SB-EXT") '(and) '(or))
       (sb-ext:unpin-thread)))))

(defmacro %swar-run-declaim (name)
  "Declare the type of the general runner NAME and keep it out of line."
  `(declaim (notinline ,name)
            (ftype (function ((unsigned-byte 60) fixnum fixnum
                              bit bit bit (unsigned-byte 24) boolean)
                             (values fixnum fixnum fixnum fixnum
                                     bit bit bit (unsigned-byte 24)
                                     &optional))
                   ,name)))

(defmacro def-swar-general-run (name &key lines chars)
  `(progn
     (%swar-run-declaim ,name)
     (defun ,name (sap-addr start loop-end init-in-word init-any init-start-vis
                   init-ws posixly-correct)
       (declare (type (unsigned-byte 60) sap-addr)
                (type fixnum start loop-end)
                (type bit init-in-word init-any init-start-vis)
                (type (unsigned-byte 24) init-ws)
                (type boolean posixly-correct)
                (optimize (speed 3) (safety 1))
                ,@(%unpin-declarations))
       (let ((sap (sb-sys:int-sap sap-addr))
             (i start)
             (lines 0)
             (words 0)
             (chars 0)
             (prev-in-word init-in-word)
             (any-event init-any)
             (starts-with-vis init-start-vis)
             (word-state init-ws)
             (ascii-streak 0))
         (declare (type sb-sys:system-area-pointer sap)
                  (type fixnum i lines words chars ascii-streak)
                  (type bit prev-in-word any-event starts-with-vis)
                  (type (unsigned-byte 24) word-state)
                  (ignorable lines chars))
         (loop while (< i loop-end) do
           (let* ((c (sb-sys:sap-ref-64 sap i))
                  (hi (logand c #x8080808080808080)))
             (declare (type (unsigned-byte 64) c hi))
             ,@(when lines `((incf lines (swar:new-line-count c))))
             (if (and (zerop word-state) (zerop hi))
                 (progn
                   (step-ascii-swar! c prev-in-word words
                                     any-event starts-with-vis)
                   ,@(when chars `((incf chars 8)))
                   (incf i 8)
                   (incf ascii-streak)
                   (when (>= ascii-streak 4) (return)))
                 (%swar-general-word sap i c hi word-state posixly-correct
                   prev-in-word words any-event starts-with-vis chars
                   ascii-streak ,chars))))
         (values i lines words chars prev-in-word any-event starts-with-vis
                 word-state)))))

(def-swar-general-run %swar-utf8-gen-w)
(def-swar-general-run %swar-utf8-gen-lw  :lines t)
(def-swar-general-run %swar-utf8-gen-wc  :chars t)
(def-swar-general-run %swar-utf8-gen-lwc :lines t :chars t)

(defmacro %word-swar-han
    (c hi lo m-ge-e4 word-state prev-in-word words any-event starts-with-vis
      chars i chars-p)
  "Count the word C, which holds only ASCII and Han characters, and step I
past it.  CHARS-P says if characters are counted."
  `(let* ((m-cont (logxor ,hi
                          (swar:gen-ge-hi-mask ,lo ,hi #xC0)))
          (ok3-2nd (logand m-cont
                           (sh1-80 ,m-ge-e4
                                   (ldb (byte 1 1)
                                        ,word-state))))
          (end3 (logand m-cont
                        (sh1-80 ok3-2nd
                                (ldb (byte 1 4)
                                     ,word-state))))
          (b1 (ash ,m-ge-e4 -63))
          (b4 (ash ok3-2nd -63))
          (ws-ascii (if (= ,hi #x8080808080808080)
                        0 (swar:gen-white-space-mask ,c)))
          (vis-ascii (if (= ,hi #x8080808080808080)
                         0 (swar:gen-ascii-vis-mask ,c ws-ascii))))
     (declare (type (unsigned-byte 64)
                    m-cont ok3-2nd end3 b1 b4 ws-ascii
                    vis-ascii))
     (setf ,word-state (logior (ash b1 1) (ash b1 19)
                              (ash b4 4) (ash b4 20)))
     ,@(when chars-p
         `((incf ,chars
                 (swar:fpopcount
                  (logior (logxor ,hi #x8080808080808080)
                          end3)))))
     (step-3state-swar! ws-ascii (logior vis-ascii end3)
                        ,prev-in-word ,words
                        ,any-event ,starts-with-vis)
     (incf ,i 8)))

(defmacro %word-swar-two-byte-step
    (sap i c hi end2 ws2 c1-ctrl guar2 posixly-correct prev-in-word words
      any-event starts-with-vis)
  "Count the words of the word C from the masks of its 1 and 2 byte
characters, and step I past it."
  `(let* ((ws-ascii (if (= ,hi #x8080808080808080)
                        0 (swar:gen-white-space-mask ,c)))
          (vis-ascii (if (= ,hi #x8080808080808080)
                         0 (swar:gen-ascii-vis-mask ,c ws-ascii)))
          (ws-all (logior ws-ascii ,ws2))
          (non-ascii-vis (logandc2 ,end2
                                   (logior ,ws2 ,c1-ctrl)))
          (needs-check (logandc2 non-ascii-vis ,guar2))
          (vis (logior vis-ascii non-ascii-vis)))
     (declare (type (unsigned-byte 64)
                    ws-ascii vis-ascii ws-all
                    non-ascii-vis needs-check vis))
     (unless (zerop needs-check)
       (tier2-filter-vis-swar! ,sap ,i needs-check vis
                               ,end2 0 ,posixly-correct))
     (step-3state-swar! ws-all vis ,prev-in-word ,words
                        ,any-event ,starts-with-vis)
     (incf ,i 8)))

(defmacro %word-swar-two-byte
    (sap i c hi lo m-ge-c2 word-state posixly-correct prev-in-word words
      any-event starts-with-vis chars chars-p)
  "Count the word C, which holds only 1 and 2 byte characters, and step I
past it.  CHARS-P says if characters are counted."
  `(let* ((m-cont (logxor ,hi
                          (swar:gen-ge-hi-mask ,lo ,hi #xC0)))
          (end2 (logand m-cont
                        (sh1-80 ,m-ge-c2
                                (ldb (byte 1 0)
                                     ,word-state))))
          (m-c2 (logandc2 ,m-ge-c2
                          (swar:gen-ge-hi-mask ,lo ,hi #xC3)))
          (sh-c2 (sh1-80 m-c2 (ldb (byte 1 10) ,word-state)))
          (g2 (logior
               (logandc2 ,m-ge-c2
                         (swar:gen-ge-hi-mask ,lo ,hi #xCD))
               (logandc2
                (logand ,m-ge-c2
                        (swar:gen-ge-hi-mask ,lo ,hi #xD0))
                (ldb (byte 64 0) (ash ,c 5)))))
          (guar2 (logand end2
                         (sh1-80 g2
                                 (ldb (byte 1 18)
                                      ,word-state))))
          (c1-ctrl 0)
          (ws2 0))
     (declare (type (unsigned-byte 64)
                    m-cont end2 m-c2 sh-c2 g2 guar2 c1-ctrl
                    ws2))
     (%swar-c1-bytes ,c ,hi ,lo sh-c2 ,posixly-correct c1-ctrl
       ws2)
     (setf ,word-state
           (logior (ash ,m-ge-c2 -63)
                   (ash (ash m-c2 -63) 10)
                   (ash (ash g2 -63) 18)))
     ,@(when chars-p
         `((incf ,chars
                 (swar:fpopcount
                  (logior (logxor ,hi #x8080808080808080)
                          end2)))))
     (%word-swar-two-byte-step ,sap ,i ,c ,hi end2 ws2 c1-ctrl
       guar2 ,posixly-correct ,prev-in-word ,words ,any-event
       ,starts-with-vis)))

(defmacro %word-swar-general
    (sap i loop-end prev-in-word any-event starts-with-vis word-state
      posixly-correct lines words chars gen-fn lines-p chars-p)
  "Count from I on with the general runner GEN-FN, for any mix of
characters.  LINES-P and CHARS-P say what else is counted."
  `(multiple-value-bind
         (next-i dl dw dc nw-in nw-any nw-sv nw-ws)
       (,gen-fn (ldb (byte 60 0) (sb-sys:sap-int ,sap))
                ,i ,loop-end ,prev-in-word ,any-event
                ,starts-with-vis ,word-state ,posixly-correct)
     (declare (ignorable dl dc))
     (setf ,i next-i
           ,prev-in-word nw-in
           ,any-event nw-any
           ,starts-with-vis nw-sv
           ,word-state nw-ws)
     ,@(when lines-p `((incf ,lines dl)))
     (incf ,words dw)
     ,@(when chars-p `((incf ,chars dc)))))

(defmacro %word-swar-non-ascii
    (sap i loop-end c hi word-state prev-in-word words any-event
      starts-with-vis lines chars posixly-correct gen-fn lines-p chars-p)
  "Count the word C, which has bytes over 127 or follows such a word.  The
other parameters are as in %WORD-SWAR-GENERAL."
  `(let* ((lo (logand ,c #x7F7F7F7F7F7F7F7F))
          (m-ge-c2 (swar:gen-ge-hi-mask lo ,hi #xC2))
          (m-ge-e4 (swar:gen-ge-hi-mask lo ,hi #xE4))
          (m-ge-ea (swar:gen-ge-hi-mask lo ,hi #xEA)))
     (declare (type (unsigned-byte 64) lo m-ge-c2 m-ge-e4
                    m-ge-ea))
     (cond
       ;; Tier 1B: Pure 3-byte E4..E9 Han CJK (+ ASCII)
       ((and (= m-ge-c2 m-ge-e4)
             (zerop m-ge-ea)
             (or (zerop ,word-state)
                 (= ,word-state #x080002)
                 (= ,word-state #x100010)))
        ,@(when lines-p `((incf ,lines (swar:new-line-count ,c))))
        (%word-swar-han ,c ,hi lo m-ge-e4 ,word-state ,prev-in-word
          ,words ,any-event ,starts-with-vis ,chars ,i ,chars-p))

       ;; Tier 1A: Pure 1/2-byte UTF-8 (Latin, Cyrillic,
       ;; Arabic, ...)
       ((and (zerop m-ge-e4)
             (zerop (swar:gen-ge-hi-mask lo ,hi #xE0))
             (zerop (logand ,word-state #xFBFBFE)))
        ,@(when lines-p `((incf ,lines (swar:new-line-count ,c))))
        (%word-swar-two-byte ,sap ,i ,c ,hi lo m-ge-c2 ,word-state
          ,posixly-correct ,prev-in-word ,words ,any-event
          ,starts-with-vis ,chars ,chars-p))

       ;; General 1/2/3/4-byte runner (Kana, Emoji, WS3, mixed)
       (t
        (%word-swar-general ,sap ,i ,loop-end ,prev-in-word
          ,any-event ,starts-with-vis ,word-state ,posixly-correct
          ,lines ,words ,chars ,gen-fn ,lines-p ,chars-p)))))

(defmacro %word-swar-loop
    (sap i loop-end word-state prev-in-word words any-event starts-with-vis
      lines chars posixly-correct gen-fn lines-p chars-p)
  "Count the whole words from I up to LOOP-END.  The other parameters are
as in %WORD-SWAR-GENERAL."
  `(loop while (< ,i ,loop-end) do
     (let* ((c (sb-sys:sap-ref-64 ,sap ,i))
            (hi (logand c #x8080808080808080)))
       (declare (type (unsigned-byte 64) c hi))
       (cond
         ;; Tier 0: Pure ASCII qword
         ((and (zerop ,word-state) (zerop hi))
          ,@(when lines-p `((incf ,lines (swar:new-line-count c))))
          (step-ascii-swar! c ,prev-in-word ,words
                            ,any-event ,starts-with-vis)
          ,@(when chars-p `((incf ,chars 8)))
          (incf ,i 8))

         ;; Non-ASCII / active carry
         (t
          (%word-swar-non-ascii ,sap ,i ,loop-end c hi ,word-state
            ,prev-in-word ,words ,any-event ,starts-with-vis ,lines ,chars
            ,posixly-correct ,gen-fn ,lines-p ,chars-p))))))

(defmacro def-utf8-word-swar-kernel (name &key lines chars)
  (let ((gen-fn (cond ((and lines chars) '%swar-utf8-gen-lwc)
                      (lines '%swar-utf8-gen-lw)
                      (chars '%swar-utf8-gen-wc)
                      (t '%swar-utf8-gen-w))))
    `(defun ,name (sap size init-in-word
                   &optional (init-state 0) (posixly-correct nil))
       (declare (type sb-sys:system-area-pointer sap)
                (type fixnum size)
                (type bit init-in-word)
                (type (unsigned-byte 24) init-state)
                (type boolean posixly-correct)
                (optimize (speed 3) (safety 1))
                ,@(%unpin-declarations))
       (let ((loop-end (logandc2 size 7))
             (i 0)
             (lines 0)
             (words 0)
             (chars 0)
             (prev-in-word init-in-word)
             (any-event 0)
             (starts-with-vis 0)
             (word-state (logand init-state #xFFFFFF)))
         (declare (type fixnum loop-end i lines words chars)
                  (type bit prev-in-word any-event starts-with-vis)
                  (type (unsigned-byte 24) word-state)
                  (ignorable lines chars))
         (%word-swar-loop sap i loop-end word-state prev-in-word words
           any-event starts-with-vis lines chars posixly-correct ,gen-fn
           ,lines ,chars)
         (utf8-word-tail! sap loop-end size words chars lines
                          prev-in-word any-event starts-with-vis word-state
                          posixly-correct :count-lines ,lines
                          :count-chars ,chars)
         (values ,(if lines 'lines 'nil)
                 words
                 ,(if chars 'chars 'nil)
                 prev-in-word
                 any-event
                 starts-with-vis
                 word-state)))))

#+wc-avx2
(defmacro sh1-32 (mask carry-bit)
  "MASK moved up one byte, with CARRY-BIT from the last word as bit 0."
  `(logand (logior (ash ,mask 1) ,carry-bit) #xFFFFFFFF))

#+wc-avx2
(defmacro %tag-bits-32 (tags shift)
  "The mask made of one tag bit from each byte of TAGS, the one that shifting
left by SHIFT brings to the top."
  `(u8.32-movemask (u8.32! (u64.4-shiftl ,tags ,shift))))

#+wc-avx2
(defmacro %word-avx2-four-byte
    (c sc m-ascii m-ge-f0 vis-tag m-lead4 m-80-8f m-f0 m-f4 m-emoji-b2)
  "Find the parts of the 4 byte characters in the block C.  SC is C as
signed bytes.  Sets M-LEAD4, M-80-8F, M-F0, M-F4 and M-EMOJI-B2."
  `(let ((m-ge-f5 (logandc2
                   (u8.32-movemask
                    (u8.32! (s8.32> ,sc +v32-m12+)))
                   ,m-ascii)))
     (setf ,m-lead4 (logxor ,m-ge-f0 m-ge-f5)
           ,m-80-8f (u8.32-movemask
                    (u8.32! (s8.32> +v32-m112+ ,sc)))
           ,m-f0
           (u8.32-movemask (u8.32= ,c +v32-f0+))
           ,m-f4
           (u8.32-movemask (u8.32= ,c +v32-f4+))
           ,m-emoji-b2
           (logior (u8.32-movemask
                    (u8.32= (u8.32-sat-
                             (u8.32- ,c +v32-v8c+)
                             +v32-v0e+)
                            +v32-v0+))
                   (u8.32-movemask ,vis-tag)))))

#+wc-avx2
(defmacro %word-avx2-classify
    (sap i m-ascii m-cont m-lead2 m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4 m-80-9f
      m-80-8f m-c2 m-e1 m-e2 m-e3 t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0 t-9f
      t-82 t-83 t-97-98 m-e2-safe m-emoji-b2 guar-lead ws-ascii vis-ascii
      word-state prev-in-word words any-event starts-with-vis posixly-correct
      chars chars-p)
  "Classify the block whose masks are given and count its words.  CHARS-P
says if characters are counted."
  `(multiple-value-bind
         (end1 end2 end3 end4 valid-end ws2 ws3
               c1-ctrl
          guar-end next-ws)
       (utf8-word-classify-bits
        32 ,m-ascii ,m-cont ,m-lead2 ,m-lead3 ,m-lead4
        ,m-e0 ,m-ed ,m-f0 ,m-f4 ,m-80-9f ,m-80-8f
        ,m-c2 ,m-e1 ,m-e2 ,m-e3
        ,t-80 ,t-81 ,t-e280-b3 ,t-e281-b3 ,t-9a ,t-a0 ,t-9f
        ,t-82 ,t-83 ,t-97-98 ,m-e2-safe ,m-emoji-b2
        ,guar-lead ,word-state)
     (declare (ignore end1)
              (ignorable valid-end))
     (setf ,word-state next-ws)
     ,@(when chars-p
         `((incf ,chars (fpopcount valid-end))))
     (let* ((ws-all (logior ,ws-ascii ws2 ws3))
            (non-ascii-vis
              (logior (logandc2 end2
                                (logior ws2 c1-ctrl))
                      (logandc2 end3 ws3)
                      end4))
            (needs-check (logandc2 non-ascii-vis
                                   guar-end))
            (vis (logior ,vis-ascii non-ascii-vis)))
       (declare (type (unsigned-byte 32)
                      ws-all non-ascii-vis needs-check
                      vis))
       (unless (zerop needs-check)
         (tier2-filter-vis-32! ,sap ,i needs-check vis
                               end2 end3
                               ,posixly-correct))
       (step-3state-32! ws-all vis ,prev-in-word ,words
                        ,any-event
                        ,starts-with-vis))))

#+wc-avx2
(defmacro %word-avx2-two-byte
    (sap i c m-ascii m-cont m-lead2 m-c2 m-80-9f guar-lead ws-ascii vis-ascii
      word-state prev-in-word words any-event starts-with-vis posixly-correct
      chars chars-p)
  "Count the block C, which holds only 1 and 2 byte characters.  CHARS-P
says if characters are counted."
  `(let* ((sh-c2 (sh1-32 ,m-c2 (ldb (byte 1 10) ,word-state)))
          (c1-ctrl (logand sh-c2 ,m-80-9f))
          (ws2 (if ,posixly-correct
                   0
                   (logand sh-c2
                           (u8.32-movemask
                            (u8.32= ,c +v32-va0+)))))
          (sh-l2 (sh1-32 ,m-lead2 (ldb (byte 1 0) ,word-state)))
          (end2 (logand ,m-cont sh-l2))
          (g2 (logand ,guar-lead ,m-lead2))
          (sh-g2 (sh1-32 g2 (ldb (byte 1 18) ,word-state)))
          (guar2 (logand sh-g2 end2))
          (ws-all (logior ,ws-ascii ws2))
          (non-ascii-vis
           (logandc2 end2 (logior ws2 c1-ctrl)))
          (needs-check (logandc2 non-ascii-vis guar2))
          (vis (logior ,vis-ascii non-ascii-vis)))
     (declare (type (unsigned-byte 32)
                    sh-c2 c1-ctrl ws2 sh-l2 end2 g2
                    sh-g2
                    guar2 ws-all non-ascii-vis
                    needs-check vis))
     (setf ,word-state
           (logior (ldb (byte 1 31) ,m-lead2)
                   (ash (ldb (byte 1 31) ,m-c2) 10)
                   (ash (ldb (byte 1 31) g2) 18)))
     ,@(when chars-p
         `((incf ,chars
                 (fpopcount (logior ,m-ascii end2)))))
     (unless (zerop needs-check)
       (tier2-filter-vis-32! ,sap ,i needs-check vis end2
                             0
                             ,posixly-correct))
     (step-3state-32! ws-all vis ,prev-in-word ,words
                      ,any-event ,starts-with-vis)))

#+wc-avx2
(defmacro %with-ws-tags-32 ((ws-hi-lut ws-lo-lut hi-nib lo-nib vis-tag)
                            &body body)
  "Run BODY with the masks of the tag bits bound: T-80, T-81, T-80-8A, T-AX,
T-9F, T-A0, T-9A, T-E280-B3, T-E281-B3, T-82, T-97-98 and T-83.  The
parameters are the tables and vectors that the tags are looked up with."
  `(let* ((ws-tag (u64.4!
                   (u8.32-and
                    (u8.32-shuffle ,ws-hi-lut ,hi-nib)
                    (u8.32-shuffle ,ws-lo-lut ,lo-nib))))
          (vtag64 (u64.4! ,vis-tag))
          (t-80 (%tag-bits-32 ws-tag 7))
          (t-81 (%tag-bits-32 ws-tag 6))
          (t-80-8a (%tag-bits-32 ws-tag 5))
          (t-ax (%tag-bits-32 ws-tag 4))
          (t-9f (%tag-bits-32 ws-tag 3))
          (t-a0 (%tag-bits-32 ws-tag 2))
          (t-9a (%tag-bits-32 ws-tag 1))
          (t-e280-b3 (logior t-80-8a t-ax))
          (t-e281-b3 (logior t-9f t-a0))
          (t-82 (%tag-bits-32 vtag64 3))
          (t-97-98 (%tag-bits-32 vtag64 2))
          (t-83 (%tag-bits-32 vtag64 1)))
     (declare (type (unsigned-byte 32)
                    t-80 t-81 t-80-8a t-ax t-9f t-a0 t-9a
                    t-e280-b3 t-e281-b3 t-82 t-97-98 t-83))
     ,@body))

#+wc-avx2
(defmacro %word-avx2-general
    (sap i c sc m-ascii m-cont m-80-9f m-ge-e0 m-lead2 m-c2 lo-nib hi-nib
      vis-tag guar-lead ws-ascii vis-ascii ws-hi-lut ws-lo-lut word-state
      prev-in-word words any-event starts-with-vis posixly-correct chars
      chars-p)
  "Count the block C, which has 3 or 4 byte characters.  CHARS-P says if
characters are counted."
  `(%with-ws-tags-32 (,ws-hi-lut ,ws-lo-lut ,hi-nib ,lo-nib ,vis-tag)
     (let* ((m-e1 (u8.32-movemask (u8.32= ,c +v32-ve1+)))
            (m-e2 (u8.32-movemask (u8.32= ,c +v32-ve2+)))
            (m-e3 (u8.32-movemask (u8.32= ,c +v32-ve3+)))
            (m-e2-safe (u8.32-movemask
                        (u8.32=
                         (u8.32-sat- (u8.32- ,c +v32-v94+)
                                     +v32-v17+)
                         +v32-v0+)))
            (m-ge-f0 (logandc2
                      (u8.32-movemask
                       (u8.32! (s8.32> ,sc +v32-m17+)))
                      ,m-ascii))
            (has-4b (or (not (zerop m-ge-f0))
                        (not (zerop (logand ,word-state
                                            #xC003E0)))))
            (m-lead3 (logxor ,m-ge-e0 m-ge-f0))
            (m-e0 (u8.32-movemask (u8.32= ,c +v32-e0+)))
            (m-ed (u8.32-movemask (u8.32= ,c +v32-ed+)))
            (m-lead4 0) (m-80-8f 0) (m-f0 0) (m-f4 0)
            (m-emoji-b2 0))
       (declare (type (unsigned-byte 32)
                      m-e1 m-e2 m-e3 m-e2-safe m-ge-f0
                      m-lead3 m-e0 m-ed
                      m-lead4 m-80-8f m-f0 m-f4
                      m-emoji-b2))
       (when has-4b
         (%word-avx2-four-byte ,c ,sc ,m-ascii m-ge-f0
           ,vis-tag m-lead4 m-80-8f m-f0 m-f4 m-emoji-b2))
       (%word-avx2-classify ,sap ,i ,m-ascii ,m-cont ,m-lead2
         m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4 ,m-80-9f
         m-80-8f ,m-c2 m-e1 m-e2 m-e3 t-80 t-81 t-e280-b3
         t-e281-b3 t-9a t-a0 t-9f t-82 t-83 t-97-98
         m-e2-safe m-emoji-b2 ,guar-lead ,ws-ascii
         ,vis-ascii ,word-state ,prev-in-word ,words
         ,any-event ,starts-with-vis ,posixly-correct ,chars
         ,chars-p))))

#+wc-avx2
(defmacro %ascii-ws-32 (c hi-mask)
  "The white space mask of the ASCII bytes of C.  HI-MASK marks the others."
  `(if (= ,hi-mask #xFFFFFFFF)
       0
       (ws-bits-32 ,c +v32-v0+ +v32-v9+ +v32-v4+ +v32-v32+)))

#+wc-avx2
(defmacro %word-avx2-non-ascii
    (sap i c hi-mask word-state prev-in-word words any-event starts-with-vis
      posixly-correct ws-hi-lut ws-lo-lut chars chars-p)
  "Count the block C, which has bytes over 127 or follows such a block.
HI-MASK marks those bytes.  CHARS-P says if characters are counted."
  `(let* ((sc (s8.32! ,c))
          (m-ascii (logxor #xFFFFFFFF ,hi-mask))
          (m-cont (u8.32-movemask (u8.32! (s8.32> +v32-m64+
                                                  sc))))
          (m-80-9f (u8.32-movemask (u8.32! (s8.32> +v32-m96+
                                                   sc))))
          (m-ge-c2 (logandc2
                    (u8.32-movemask
                     (u8.32! (s8.32> sc +v32-m63+)))
                    m-ascii))
          (m-ge-e0 (logandc2
                    (u8.32-movemask
                     (u8.32! (s8.32> sc +v32-m33+)))
                    m-ascii))
          (m-lead2 (logxor m-ge-c2 m-ge-e0))
          (m-c2 (u8.32-movemask (u8.32= ,c +v32-vc2+)))
          (lo-nib (u8.32-and ,c +v32-v0f+))
          (hi-nib (u8.32-and
                   (u8.32! (u64.4-shiftr (u64.4! ,c) 4))
                   +v32-v0f+))
          (vis-tag (u8.32-and
                    (u8.32-shuffle +v32-vis-hi-lut+ hi-nib)
                    (u8.32-shuffle +v32-vis-lo-lut+ lo-nib)))
          (guar-lead (logxor #xFFFFFFFF
                             (u8.32-movemask
                              (u8.32= vis-tag +v32-v0+))))
          (ws-ascii (%ascii-ws-32 ,c ,hi-mask))
          (vis-ascii (vis-bits-32 ,hi-mask ws-ascii)))
     (declare (type (unsigned-byte 32)
                    m-ascii m-cont m-80-9f m-ge-c2 m-ge-e0
                    m-lead2 m-c2 guar-lead ws-ascii
                    vis-ascii))
     (if (and (zerop m-ge-e0)
              (zerop (logand ,word-state #xFBFBFE)))
         ;; Fast 1/2-byte UTF-8 path (Latin, Cyrillic,
         ;; Arabic, ...)
         (%word-avx2-two-byte ,sap ,i ,c m-ascii m-cont m-lead2
           m-c2 m-80-9f guar-lead ws-ascii vis-ascii
           ,word-state ,prev-in-word ,words ,any-event
           ,starts-with-vis ,posixly-correct ,chars ,chars-p)
         ;; General 3/4-byte path
         (%word-avx2-general ,sap ,i ,c sc m-ascii m-cont
           m-80-9f m-ge-e0 m-lead2 m-c2 lo-nib hi-nib vis-tag
           guar-lead ws-ascii vis-ascii ,ws-hi-lut ,ws-lo-lut
           ,word-state ,prev-in-word ,words ,any-event
           ,starts-with-vis ,posixly-correct ,chars ,chars-p))))

#+wc-avx2
(defmacro %word-avx2-loop
    (sap loop-end word-state prev-in-word words any-event starts-with-vis
      lines chars posixly-correct ws-hi-lut ws-lo-lut lines-p chars-p)
  "Count the whole blocks of 32 bytes up to LOOP-END.  LINES-P and CHARS-P
say what else is counted."
  `(loop for i of-type fixnum from 0 below ,loop-end by 32
         for c of-type u8.32 = (u8.32-sap-ref ,sap i)
         for hi-mask of-type (unsigned-byte 32) = (u8.32-movemask c)
         do ,@(when lines-p
                `((incf ,lines
                        (fpopcount (u8.32-movemask (u8.32= c
                                                           +v32-v10+))))))
            (if (and (zerop ,word-state) (zerop hi-mask))
                (progn
                  (step-ascii-32!
                   (ws-bits-32 c +v32-v0+ +v32-v9+ +v32-v4+ +v32-v32+)
                   0 ,prev-in-word ,words ,any-event ,starts-with-vis)
                  ,@(when chars-p `((incf ,chars 32))))
                (%word-avx2-non-ascii ,sap i c hi-mask ,word-state
                  ,prev-in-word ,words ,any-event ,starts-with-vis
                  ,posixly-correct ,ws-hi-lut ,ws-lo-lut ,chars ,chars-p))))

#+wc-avx2
(defmacro def-utf8-word-avx2-kernel (name &key lines chars)
  `(defun ,name (sap size init-in-word
                 &optional (init-state 0) (posixly-correct nil))
     (declare (type sb-sys:system-area-pointer sap)
              (type fixnum size)
              (type bit init-in-word)
              (type (unsigned-byte 24) init-state)
              (type boolean posixly-correct)
              (optimize (speed 3) (safety 1))
              ,@(%unpin-declarations))
     (let ((loop-end (logandc2 size 31))
           (ws-hi-lut (if posixly-correct +v32-ws-posix-hi-lut+
                          +v32-ws-hi-lut+))
           (ws-lo-lut (if posixly-correct +v32-ws-posix-lo-lut+
                          +v32-ws-lo-lut+))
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
       (%word-avx2-loop sap loop-end word-state prev-in-word words any-event
         starts-with-vis lines chars posixly-correct ws-hi-lut ws-lo-lut
         ,lines ,chars)
       (utf8-word-tail! sap loop-end size words chars lines
                        prev-in-word any-event starts-with-vis word-state
                        posixly-correct :count-lines ,lines
                        :count-chars ,chars)
       (values ,(if lines 'lines 'nil)
               words
               ,(if chars 'chars 'nil)
               prev-in-word
               any-event
               starts-with-vis
               word-state))))

#+wc-avx512
(defmacro sh1-64 (mask carry-bit)
  "MASK moved up one byte, with CARRY-BIT from the last word as bit 0."
  `(logand (logior (ash ,mask 1) ,carry-bit) #xFFFFFFFFFFFFFFFF))

#+wc-avx512
(defmacro %le-mask-64 (c limit)
  "The mask of the bytes of C that are at most the byte of the vector LIMIT."
  `(mask64-bits (avx512bw:u8.64-mask<= ,c ,limit)))

#+wc-avx512
(defmacro %eq-mask-64 (c byte)
  "The mask of the bytes of C that equal the byte of the vector BYTE."
  `(mask64-bits (avx512bw:u8.64-mask= ,c ,byte)))

#+wc-avx512
(defmacro %tag-mask-64 (tags bit)
  "The mask of the bytes of TAGS that have the bit of the vector BIT set."
  `(mask64-bits (avx512bw:u8.64-mask/= (avx512bw:u8.64-and ,tags ,bit)
                                       +utf8-v00+)))

#+wc-avx512
(defmacro %word-avx512-burst
    (sap i loop-end word-state prev-in-word words any-event starts-with-vis
      lines chars ws-lut lf-vec v7f lines-p chars-p)
  "Count blocks of 256 ASCII bytes from I on, for as long as they come.
LINES-P and CHARS-P say what else is counted."
  `(loop while (and (zerop ,word-state) (<= (+ ,i 256) ,loop-end))
         do (let* ((c0 (avx512bw:u8.64-sap-ref ,sap ,i))
                   (c1 (avx512bw:u8.64-sap-ref ,sap (+ ,i 64)))
                   (c2 (avx512bw:u8.64-sap-ref ,sap (+ ,i 128)))
                   (c3 (avx512bw:u8.64-sap-ref ,sap (+ ,i 192)))
                   (c-or (avx512bw:u8.64-or
                          (avx512bw:u8.64-or c0 c1)
                          (avx512bw:u8.64-or c2 c3))))
              (if (= (%le-mask-64 c-or ,v7f)
                     #xFFFFFFFFFFFFFFFF)
                  (progn
                    ,@(when lines-p
                        `((incf ,lines
                                (+ (popcount64 (line-bits-512 c0
                                                              ,lf-vec))
                                   (popcount64 (line-bits-512 c1
                                                              ,lf-vec))
                                   (popcount64 (line-bits-512 c2
                                                              ,lf-vec))
                                   (popcount64
                                    (line-bits-512 c3 ,lf-vec))))))
                    (step-ascii-64! (ws-bits-512 c0 ,ws-lut)
                                    #xFFFFFFFFFFFFFFFF ,prev-in-word
                                    ,words ,any-event ,starts-with-vis)
                    (step-ascii-64! (ws-bits-512 c1 ,ws-lut)
                                    #xFFFFFFFFFFFFFFFF ,prev-in-word
                                    ,words ,any-event ,starts-with-vis)
                    (step-ascii-64! (ws-bits-512 c2 ,ws-lut)
                                    #xFFFFFFFFFFFFFFFF ,prev-in-word
                                    ,words ,any-event ,starts-with-vis)
                    (step-ascii-64! (ws-bits-512 c3 ,ws-lut)
                                    #xFFFFFFFFFFFFFFFF ,prev-in-word
                                    ,words ,any-event ,starts-with-vis)
                    ,@(when chars-p `((incf ,chars 256)))
                    (incf ,i 256))
                  (return)))))

#+wc-avx512
(defmacro %word-avx512-four-byte
    (c vis-tag m-ascii m-00-ef m-80-8f m-lead4 m-f0 m-f4 m-emoji-b2)
  "Find the parts of the 4 byte characters in the block C.  Sets M-80-8F,
M-LEAD4, M-F0, M-F4 and M-EMOJI-B2."
  `(let ((m-00-8f (%le-mask-64 ,c +utf8-v8f+))
         (m-00-f4 (%le-mask-64 ,c +utf8-vf4+))
         (t-a4-a7 (%tag-mask-64 ,vis-tag +utf8-v80+)))
     (setf ,m-80-8f (logxor m-00-8f ,m-ascii)
           ,m-lead4 (logxor m-00-f4 ,m-00-ef)
           ,m-f0    (%eq-mask-64 ,c +utf8-vf0+)
           ,m-f4    (%eq-mask-64 ,c +utf8-vf4+)
           ,m-emoji-b2
           (logior (mask64-bits
                    (avx512bw:u8.64-mask<=
                     (avx512bw:u8.64- ,c +utf8-v8c+)
                     +utf8-v0e+))
                   t-a4-a7))))

#+wc-avx512
(defmacro %word-avx512-classify
    (sap i m-ascii m-cont m-lead2 m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4 m-80-9f
      m-80-8f m-c2 m-e1 m-e2 m-e3 t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0 t-9f
      t-82 t-83 t-97-98 m-e2-safe m-emoji-b2 guar-lead ws-ascii vis-ascii
      word-state prev-in-word words any-event starts-with-vis posixly-correct
      chars chars-p)
  "Classify the block whose masks are given and count its words.  CHARS-P
says if characters are counted."
  `(multiple-value-bind
         (end1 end2 end3 end4 valid-end ws2 ws3 c1-ctrl
          guar-end next-ws)
       (utf8-word-classify-bits
        64 ,m-ascii ,m-cont ,m-lead2 ,m-lead3 ,m-lead4
        ,m-e0 ,m-ed ,m-f0 ,m-f4 ,m-80-9f ,m-80-8f
        ,m-c2 ,m-e1 ,m-e2 ,m-e3
        ,t-80 ,t-81 ,t-e280-b3 ,t-e281-b3 ,t-9a ,t-a0 ,t-9f
        ,t-82 ,t-83 ,t-97-98 ,m-e2-safe ,m-emoji-b2
        ,guar-lead ,word-state)
     (declare (ignore end1)
              (ignorable valid-end))
     (setf ,word-state next-ws)
     ,@(when chars-p
         `((incf ,chars (popcount64 valid-end))))
     (let* ((ws-all (logior ,ws-ascii ws2 ws3))
            (non-ascii-vis
              (logior (logandc2 end2
                                (logior ws2 c1-ctrl))
                      (logandc2 end3 ws3)
                      end4))
            (needs-check (logandc2 non-ascii-vis
                                   guar-end))
            (vis (logior ,vis-ascii non-ascii-vis)))
       (declare (type (unsigned-byte 64)
                      ws-all non-ascii-vis needs-check
                      vis))
       (unless (zerop needs-check)
         (tier2-filter-vis-64! ,sap ,i needs-check vis
                               end2 end3
                               ,posixly-correct))
       (step-3state-64! ws-all vis ,prev-in-word ,words
                        ,any-event
                        ,starts-with-vis))))

#+wc-avx512
(defmacro %word-avx512-two-byte
    (sap i c m-ascii m-00-c1 m-cont m-c2 m-80-9f guar-lead ws-ascii vis-ascii
      word-state prev-in-word words any-event starts-with-vis posixly-correct
      chars chars-p)
  "Count the block C, which holds only 1 and 2 byte characters.  CHARS-P
says if characters are counted."
  `(let* ((m-lead2 (logxor #xFFFFFFFFFFFFFFFF ,m-00-c1))
          (sh-c2 (sh1-64 ,m-c2 (ldb (byte 1 10) ,word-state)))
          (c1-ctrl (logand sh-c2 ,m-80-9f))
          (ws2 (if ,posixly-correct
                   0
                   (logand sh-c2
                           (%eq-mask-64 ,c +utf8-va0+))))
          (sh-l2 (sh1-64 m-lead2 (ldb (byte 1 0) ,word-state)))
          (end2 (logand ,m-cont sh-l2))
          (g2 (logand ,guar-lead m-lead2))
          (sh-g2 (sh1-64 g2 (ldb (byte 1 18) ,word-state)))
          (guar2 (logand sh-g2 end2))
          (ws-all (logior ,ws-ascii ws2))
          (non-ascii-vis (logandc2 end2
                                   (logior ws2 c1-ctrl)))
          (needs-check (logandc2 non-ascii-vis guar2))
          (vis (logior ,vis-ascii non-ascii-vis)))
     (declare (type (unsigned-byte 64)
                    m-lead2 sh-c2 c1-ctrl ws2 sh-l2 end2
                    g2 sh-g2 guar2 ws-all non-ascii-vis
                    needs-check vis))
     (setf ,word-state
           (logior (ldb (byte 1 63) m-lead2)
                   (ash (ldb (byte 1 63) ,m-c2) 10)
                   (ash (ldb (byte 1 63) g2) 18)))
     ,@(when chars-p
         `((incf ,chars
                 (popcount64 (logior ,m-ascii end2)))))
     (unless (zerop needs-check)
       (tier2-filter-vis-64! ,sap ,i needs-check vis end2 0
                             ,posixly-correct))
     (step-3state-64! ws-all vis ,prev-in-word ,words
                      ,any-event ,starts-with-vis)))

#+wc-avx512
(defmacro %with-ws-tags-64 ((ws-hi-lut ws-lo-lut hi-nib lo-nib vis-tag)
                            &body body)
  "Run BODY with the masks of the tag bits bound: T-80, T-81, T-E280-B3,
T-E281-B3, T-9A, T-A0, T-9F, T-82, T-97-98 and T-83.  The parameters are the
tables and vectors that the tags are looked up with."
  `(let* ((ws-tag (avx512bw:u8.64-and
                   (avx512bw:u8.64-shuffle ,ws-hi-lut ,hi-nib)
                   (avx512bw:u8.64-shuffle ,ws-lo-lut ,lo-nib)))
          (t-80 (%tag-mask-64 ws-tag +utf8-v01+))
          (t-81 (%tag-mask-64 ws-tag +utf8-v02+))
          (t-e280-b3 (%tag-mask-64 ws-tag +utf8-v0c+))
          (t-e281-b3 (%tag-mask-64 ws-tag +utf8-v30+))
          (t-9a (%tag-mask-64 ws-tag +utf8-v40+))
          (t-a0 (%tag-mask-64 ws-tag +utf8-v20+))
          (t-9f (%tag-mask-64 ws-tag +utf8-v10+))
          (t-82 (%tag-mask-64 ,vis-tag +utf8-v10+))
          (t-97-98 (%tag-mask-64 ,vis-tag +utf8-v20+))
          (t-83 (%tag-mask-64 ,vis-tag +utf8-v40+)))
     (declare (type (unsigned-byte 64)
                    t-80 t-81 t-e280-b3 t-e281-b3 t-9a t-a0 t-9f t-82
                    t-97-98 t-83))
     ,@body))

#+wc-avx512
(defmacro %word-avx512-general
    (sap i c vis-tag m-ascii m-cont m-80-9f m-c2 m-00-c1 m-00-df lo-nib
      hi-nib guar-lead ws-ascii vis-ascii ws-hi-lut ws-lo-lut word-state
      prev-in-word words any-event starts-with-vis posixly-correct chars
      chars-p)
  "Count the block C, which has 3 or 4 byte characters.  CHARS-P says if
characters are counted."
  `(%with-ws-tags-64 (,ws-hi-lut ,ws-lo-lut ,hi-nib ,lo-nib ,vis-tag)
     (let* ((m-e2-safe (mask64-bits
                        (avx512bw:u8.64-mask<=
                         (avx512bw:u8.64- ,c +utf8-v94+)
                         +utf8-v17+)))
            (m-00-ef (%le-mask-64 ,c +utf8-vef+))
            (has-4b (or (/= m-00-ef #xFFFFFFFFFFFFFFFF)
                        (not (zerop (logand ,word-state
                                            #xC003E0)))))
            (m-lead2 (logxor ,m-00-df ,m-00-c1))
            (m-lead3 (logxor m-00-ef ,m-00-df))
            (m-e0    (%eq-mask-64 ,c +utf8-ve0+))
            (m-ed    (%eq-mask-64 ,c +utf8-ved+))
            (m-e1    (%eq-mask-64 ,c +utf8-ve1+))
            (m-e2    (%eq-mask-64 ,c +utf8-ve2+))
            (m-e3    (%eq-mask-64 ,c +utf8-ve3+))
            (m-80-8f 0) (m-lead4 0) (m-f0 0) (m-f4 0)
            (m-emoji-b2 0))
       (declare (type (unsigned-byte 64)
                      m-e2-safe
                      m-00-ef m-lead2 m-lead3 m-e0 m-ed
                      m-e1 m-e2 m-e3 m-80-8f m-lead4 m-f0
                      m-f4 m-emoji-b2))
       (when has-4b
         (%word-avx512-four-byte ,c ,vis-tag ,m-ascii
           m-00-ef m-80-8f m-lead4 m-f0 m-f4 m-emoji-b2))
       (%word-avx512-classify ,sap ,i ,m-ascii ,m-cont
         m-lead2 m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4
         ,m-80-9f m-80-8f ,m-c2 m-e1 m-e2 m-e3 t-80 t-81
         t-e280-b3 t-e281-b3 t-9a t-a0 t-9f t-82 t-83
         t-97-98 m-e2-safe m-emoji-b2 ,guar-lead ,ws-ascii
         ,vis-ascii ,word-state ,prev-in-word ,words ,any-event
         ,starts-with-vis ,posixly-correct ,chars ,chars-p))))

#+wc-avx512
(defmacro %word-avx512-non-ascii
    (sap i c m-ascii word-state prev-in-word words any-event starts-with-vis
      posixly-correct ws-lut ws-hi-lut ws-lo-lut chars chars-p)
  "Count the block C, which has bytes over 127 or follows such a block.
M-ASCII marks the other bytes.  CHARS-P says if characters are counted."
  `(let* ((lo-nib (avx512bw:u8.64-and ,c +utf8-v0f+))
          (hi-nib (avx512bw:u8.64-and
                   (avx512bw:u8.64!
                    (avx512bw:u16.32-shiftr
                     (avx512bw:u16.32! ,c) 4))
                   +utf8-v0f+))
          (vis-tag (avx512bw:u8.64-and
                    (avx512bw:u8.64-shuffle +utf8-vis-hi-lut+
                                            hi-nib)
                    (avx512bw:u8.64-shuffle +utf8-vis-lo-lut+
                                            lo-nib)))
          (guar-lead (mask64-bits
                      (avx512bw:u8.64-mask/= vis-tag
                                             +utf8-v00+)))
          (m-00-9f
           (%le-mask-64 ,c +utf8-v9f+))
          (m-00-bf
           (%le-mask-64 ,c +utf8-vbf+))
          (m-00-c1
           (%le-mask-64 ,c +utf8-vc1+))
          (m-00-df
           (%le-mask-64 ,c +utf8-vdf+))
          (m-80-9f (logxor m-00-9f ,m-ascii))
          (m-cont  (logxor m-00-bf ,m-ascii))
          (m-c2
           (%eq-mask-64 ,c +utf8-vc2+))
          (ws-ascii (if (zerop ,m-ascii) 0
                        (ws-bits-512 ,c ,ws-lut)))
          (vis-ascii (logxor ,m-ascii ws-ascii)))
     (declare (type avx512bw:u8.64 lo-nib hi-nib vis-tag)
              (type (unsigned-byte 64)
                    guar-lead m-00-9f m-00-bf m-00-c1 m-00-df
                    m-80-9f m-cont m-c2 ws-ascii vis-ascii))
     (if (and (= m-00-df #xFFFFFFFFFFFFFFFF)
              (zerop (logand ,word-state #xFBFBFE)))
         ;; Fast 1/2-byte UTF-8 path (Latin, Cyrillic,
         ;; Arabic, ...)
         (%word-avx512-two-byte ,sap ,i ,c ,m-ascii m-00-c1
           m-cont m-c2 m-80-9f guar-lead ws-ascii vis-ascii
           ,word-state ,prev-in-word ,words ,any-event
           ,starts-with-vis ,posixly-correct ,chars ,chars-p)
         ;; General 3/4-byte path
         (%word-avx512-general ,sap ,i ,c vis-tag ,m-ascii m-cont
           m-80-9f m-c2 m-00-c1 m-00-df lo-nib hi-nib
           guar-lead ws-ascii vis-ascii ,ws-hi-lut ,ws-lo-lut
           ,word-state ,prev-in-word ,words ,any-event
           ,starts-with-vis ,posixly-correct ,chars ,chars-p))))

#+wc-avx512
(defmacro %word-avx512-step
    (sap i loop-end word-state prev-in-word words any-event starts-with-vis
      lines chars posixly-correct ws-lut lf-vec v7f ws-hi-lut
      ws-lo-lut lines-p chars-p)
  "Count the block of 64 bytes at I, if there is one.  LINES-P and CHARS-P
say what else is counted."
  `(when (< ,i ,loop-end)
     (let* ((c (avx512bw:u8.64-sap-ref ,sap ,i))
            (m-ascii (%le-mask-64 c ,v7f)))
       (declare (type avx512bw:u8.64 c)
                (type (unsigned-byte 64) m-ascii))
       ,@(when lines-p
           `((incf ,lines (popcount64 (line-bits-512 c ,lf-vec)))))
       (if (and (zerop ,word-state)
                (= m-ascii #xFFFFFFFFFFFFFFFF))
           (progn
             (step-ascii-64! (ws-bits-512 c ,ws-lut) #xFFFFFFFFFFFFFFFF
                             ,prev-in-word ,words
                             ,any-event ,starts-with-vis)
             ,@(when chars-p `((incf ,chars 64))))
           (%word-avx512-non-ascii ,sap ,i c m-ascii ,word-state
             ,prev-in-word ,words ,any-event ,starts-with-vis
             ,posixly-correct ,ws-lut ,ws-hi-lut ,ws-lo-lut ,chars
             ,chars-p))
     (incf ,i 64))))

#+wc-avx512
(defmacro %word-avx512-finish
    (sap loop-end size words chars lines prev-in-word any-event
      starts-with-vis word-state posixly-correct lines-p chars-p)
  "Count the bytes from LOOP-END to SIZE and return the kernel's values.
LINES-P and CHARS-P say if lines and characters are counted."
  `(progn
     (utf8-word-tail! ,sap ,loop-end ,size ,words ,chars ,lines
                      ,prev-in-word ,any-event ,starts-with-vis ,word-state
                      ,posixly-correct :count-lines ,lines-p
                      :count-chars ,chars-p)
     (values ,(if lines-p `(the fixnum ,lines) nil)
             (the fixnum ,words)
             ,(if chars-p `(the fixnum ,chars) nil)
             ,prev-in-word
             ,any-event
             ,starts-with-vis
             ,word-state)))

#+wc-avx512
(defmacro def-utf8-word-avx512-kernel (name &key lines chars)
  `(defun ,name (sap size init-in-word
                 &optional (init-state 0) (posixly-correct nil))
     (declare (type sb-sys:system-area-pointer sap)
              (type fixnum size)
              (type bit init-in-word)
              (type (unsigned-byte 24) init-state)
              (type boolean posixly-correct)
              (optimize (speed 3) (safety 1))
              ,@(%unpin-declarations))
     (let ((loop-end (logandc2 size 63))
           (ws-lut +ws-lut+)
           (lf-vec +lf-vec+)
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
                (type avx512bw:u8.64 ws-lut lf-vec v7f
                      ws-hi-lut ws-lo-lut)
                (type (unsigned-byte 62) lines words chars)
                (type bit prev-in-word any-event starts-with-vis)
                (type (unsigned-byte 24) word-state)
                (ignorable lf-vec lines chars))
       (let ((i 0))
         (declare (type fixnum i))
         (loop while (< i loop-end) do
           ;; Tier-0 256B unrolled ASCII burst
           (%word-avx512-burst sap i loop-end word-state prev-in-word words
             any-event starts-with-vis lines chars ws-lut lf-vec v7f
             ,lines ,chars)
           (%word-avx512-step sap i loop-end word-state prev-in-word words
             any-event starts-with-vis lines chars posixly-correct ws-lut
             lf-vec v7f ws-hi-lut ws-lo-lut ,lines ,chars)))
       (%word-avx512-finish sap loop-end size words chars lines prev-in-word
         any-event starts-with-vis word-state posixly-correct ,lines ,chars))))

;;; kernels/common.cl ends here
