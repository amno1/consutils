;;; swar.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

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

;;; Commentary:

;; 64-bit branchless SWAR macros and VOPs for Common Lisp wordcount.

;;; Code:

(declaim (optimize (speed 3) (safety 1)))

(in-package #:swar)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (pushnew :popcnt sb-c:*backend-subfeatures*))

(defmacro gen-white-space-mask (chunk)
  (let ((c (gensym "CHUNK")))
    `(let* ((,c ,chunk)
            ;; space mask (b == 32): Mycroft zero-byte with 0x80 pre-set to
            ;; isolate byte lanes
            (x (logxor ,c #x2020202020202020))
            (sub (ldb (byte 64 0)
                      (- (logior x #x8080808080808080) #x0101010101010101)))
            (space (logandc2 #x8080808080808080 (logior sub x)))
            ;; 9 <= b <= 13 (control whitespace): carry-free addition on 7-bit
            ;; lanes
            (lo (logand ,c #x7F7F7F7F7F7F7F7F))
            (ge9 (ldb (byte 64 0) (+ lo #x7777777777777777)))
            (gt13 (ldb (byte 64 0) (+ lo #x7272727272727272)))
            (range (logand (logandc2 ge9 (logior gt13 ,c))
                           #x8080808080808080)))
       (declare (type (unsigned-byte 64) ,c x sub space lo ge9 gt13 range))
       (logior space range))))

(defmacro gen-ascii-vis-mask (chunk)
  (let ((c (gensym "CHUNK")))
    `(let* ((,c ,chunk)
            ;; 33 <= b <= 126 (#x21..#x7E): bit 7 must be 0, lo in 33..126
            (lo (logand ,c #x7F7F7F7F7F7F7F7F))
            (ge33 (ldb (byte 64 0) (+ lo #x5F5F5F5F5F5F5F5F)))
            (eq127 (ldb (byte 64 0) (+ lo #x0101010101010101))))
       (declare (type (unsigned-byte 64) ,c lo ge33 eq127))
       (logand (logandc2 ge33 (logior eq127 ,c)) #x8080808080808080))))

(defmacro pack-msb-bits-8 (mask)
  `(the (unsigned-byte 8)
        (ash (ldb (byte 64 0)
                  (* (the (unsigned-byte 64) ,mask) #x0002040810204081))
             -56)))

(defmacro word-crossing-count (curr prev)
  (let ((c (gensym "CURR"))
        (p (gensym "PREV")))
    `(let* ((,c ,curr)
            (,p ,prev)
            (shifted (logior (ldb (byte 64 0) (ash ,c 8)) ,p))
            (transitions (logand shifted (lognot ,c) #x8080808080808080)))
       (declare (type (unsigned-byte 64) ,c shifted transitions)
                (type (unsigned-byte 8) ,p))
       (sb-c::%primitive conslib.common::fpopcount-boxed transitions))))

(defmacro new-line-count (chunk)
  (let ((c (gensym "CHUNK")))
    `(let* ((,c ,chunk)
            (x (logxor ,c #x0A0A0A0A0A0A0A0A))
            (sub (ldb (byte 64 0)
                      (- (logior x #x8080808080808080) #x0101010101010101)))
            (r (logandc2 #x8080808080808080 (logior sub x))))
       (declare (type (unsigned-byte 64) ,c x sub r))
       (sb-c::%primitive conslib.common::fpopcount-boxed r))))

(defmacro null-byte-count (chunk)
  (let ((c (gensym "CHUNK")))
    `(let* ((,c ,chunk)
            (sub (ldb (byte 64 0)
                      (- (logior ,c #x8080808080808080) #x0101010101010101)))
            (r (logandc2 #x8080808080808080 (logior sub ,c))))
       (declare (type (unsigned-byte 64) ,c sub r))
       (sb-c::%primitive conslib.common::fpopcount-boxed r))))

(defmacro utf8-count-fast (chunk)
  (let ((c (gensym "CHUNK")))
    `(let* ((,c ,chunk)
            (shifted (ldb (byte 64 0) (ash ,c 1)))
            (cont-mask (logand ,c (lognot shifted) #x8080808080808080))
            (cont-count (sb-c::%primitive
                         conslib.common::fpopcount-unboxed cont-mask)))
       (declare (type (unsigned-byte 64) ,c shifted cont-mask)
                (type fixnum cont-count))
       (the fixnum (- 8 cont-count)))))

(defmacro gen-eq-mask (chunk byte-val)
  (declare (optimize (speed 1)))
  (let ((c (gensym "C"))
        (x (gensym "X"))
        (sub (gensym "SUB"))
        (splat (* (the (unsigned-byte 8) byte-val) #x0101010101010101)))
    `(let* ((,c ,chunk)
            (,x (logxor ,c ,splat))
            (,sub (ldb (byte 64 0)
                       (- (logior ,x #x8080808080808080) #x0101010101010101))))
       (declare (type (unsigned-byte 64) ,c ,x ,sub))
       (logandc2 #x8080808080808080 (logior ,sub ,x)))))

(defmacro gen-ge-hi-mask (lo hi threshold)
  (declare (optimize (speed 1)))
  (let ((add-const (* (- 256 (the (integer 128 255) threshold))
                      #x0101010101010101)))
    `(logand ,hi (ldb (byte 64 0) (+ ,lo ,add-const)))))

(defmacro utf8-validate-bits
    (width m-ascii m-cont m-lead2 m-lead3 m-lead4 m-e0 m-ed m-f0 m-f4
     m-80-9f m-80-8f state)
  (declare (optimize (speed 1)))
  (let ((wmask (1- (ash 1 width)))
        (top-bit (1- width))
        (wtype `(unsigned-byte ,width)))
    (labels ((sh1 (expr cexpr)
               `(the ,wtype (logior (logand (ash ,expr 1) ,wmask) ,cexpr)))
             (msb (expr)
               `(ldb (byte 1 ,top-bit) ,expr)))
      `(let* ((s (the (unsigned-byte 10) ,state))
              (ma ,m-ascii)
              (mc ,m-cont)
              (ml2 ,m-lead2)
              (ml3 ,m-lead3)
              (ml4 ,m-lead4)
              (me0 ,m-e0)
              (med ,m-ed)
              (mf0 ,m-f0)
              (mf4 ,m-f4)
              (m80-9f ,m-80-9f)
              (m80-8f ,m-80-8f)
              (end1 ma)
              (end2 (logand mc ,(sh1 'ml2 '(ldb (byte 1 0) s))))
              (sh-lead3 ,(sh1 'ml3 '(ldb (byte 1 1) s)))
              (sh-e0 ,(sh1 'me0 '(ldb (byte 1 2) s)))
              (sh-ed ,(sh1 'med '(ldb (byte 1 3) s)))
              (sh-e-plain (logandc2 sh-lead3 (logior sh-e0 sh-ed)))
              (m-a0-bf (logandc2 mc m80-9f))
              (ok3-2nd (logior (logand sh-e0 m-a0-bf)
                               (logand sh-ed m80-9f)
                               (logand sh-e-plain mc)))
              (end3 (logand mc ,(sh1 'ok3-2nd '(ldb (byte 1 4) s))))
              (sh-lead4 ,(sh1 'ml4 '(ldb (byte 1 5) s)))
              (sh-f0 ,(sh1 'mf0 '(ldb (byte 1 6) s)))
              (sh-f4 ,(sh1 'mf4 '(ldb (byte 1 7) s)))
              (sh-f-plain (logandc2 sh-lead4 (logior sh-f0 sh-f4)))
              (m-90-bf (logandc2 mc m80-8f))
              (ok4-2nd (logior (logand sh-f0 m-90-bf)
                               (logand sh-f4 m80-8f)
                               (logand sh-f-plain mc)))
              (ok4-3rd (logand mc ,(sh1 'ok4-2nd '(ldb (byte 1 8) s))))
              (end4 (logand mc ,(sh1 'ok4-3rd '(ldb (byte 1 9) s))))
              (valid-end (logior end1 end2 end3 end4))
              (next-state
                (logior ,(msb 'ml2)
                        (ash ,(msb 'ml3) 1)
                        (ash ,(msb 'me0) 2)
                        (ash ,(msb 'med) 3)
                        (ash ,(msb 'ok3-2nd) 4)
                        (ash ,(msb 'ml4) 5)
                        (ash ,(msb 'mf0) 6)
                        (ash ,(msb 'mf4) 7)
                        (ash ,(msb 'ok4-2nd) 8)
                        (ash ,(msb 'ok4-3rd) 9))))
         (declare (type (unsigned-byte 10) s next-state)
                  (type ,wtype ma mc ml2 ml3 ml4 me0 med mf0 mf4 m80-9f m80-8f
                        end1 end2 sh-lead3 sh-e0 sh-ed sh-e-plain m-a0-bf
                        ok3-2nd
                        end3 sh-lead4 sh-f0 sh-f4 sh-f-plain m-90-bf ok4-2nd
                        ok4-3rd end4 valid-end))
         (values end1 end2 end3 end4 valid-end next-state
                 ok3-2nd ok4-2nd ok4-3rd)))))

(defmacro utf8-count-strict (chunk &optional (init-state 0))
  (let ((c (gensym "CHUNK"))
        (p (gensym "INIT-STATE")))
    (labels ((sh1-80 (expr bit-idx)
               `(logior (ldb (byte 64 0)
                             (ash (the (unsigned-byte 64) ,expr) 8))
                        (the (unsigned-byte 64)
                             (ash (the bit (ldb (byte 1 ,bit-idx) ,p)) 7)))))
      `(let* ((,c ,chunk)
              (,p (the (unsigned-byte 10) ,init-state))
              (lo (logand ,c #x7F7F7F7F7F7F7F7F))
              (hi (logand ,c #x8080808080808080)))
         (declare (type (unsigned-byte 64) ,c lo hi)
                  (type (unsigned-byte 10) ,p))
         (if (and (zerop ,p) (zerop hi))
             (values 8 0)
             (let* ((m-ascii (logxor hi #x8080808080808080))
                    (m-ge-c0 (gen-ge-hi-mask lo hi #xC0))
                    (m-ge-c2 (gen-ge-hi-mask lo hi #xC2))
                    (m-ge-e0 (gen-ge-hi-mask lo hi #xE0))
                    (m-cont  (logxor hi m-ge-c0))
                    (m-lead2 (logxor m-ge-c2 m-ge-e0))
                    (end2    (logand m-cont ,(sh1-80 'm-lead2 0)))
                    (m-ge-f0 (if (zerop m-ge-e0) 0
                                 (gen-ge-hi-mask lo hi #xF0)))
                    (m-lead3 (logxor m-ge-e0 m-ge-f0))
                    (m-e0 0) (m-ed 0) (ok3-2nd 0) (end3 0)
                    (m-lead4 0) (m-f0 0) (m-f4 0) (ok4-2nd 0) (ok4-3rd 0)
                    (end4 0))
               (declare (type (unsigned-byte 64)
                              m-ascii m-ge-c0 m-ge-c2 m-ge-e0 m-cont m-lead2
                              end2
                              m-ge-f0 m-lead3 m-e0 m-ed ok3-2nd end3
                              m-lead4 m-f0 m-f4 ok4-2nd ok4-3rd end4))
               (unless (and (zerop m-lead3) (zerop (logand ,p #x01E)))
                 (unless (zerop m-lead3)
                   (setf m-e0 (logandc2 m-lead3 (gen-ge-hi-mask lo hi #xE1))
                         m-ed (gen-eq-mask ,c #xED)))
                 (let ((sh-l3 ,(sh1-80 'm-lead3 1))
                       (sh-e0 ,(sh1-80 'm-e0 2))
                       (sh-ed ,(sh1-80 'm-ed 3)))
                   (if (and (zerop sh-e0) (zerop sh-ed))
                       (setf ok3-2nd (logand sh-l3 m-cont))
                       (let* ((m809f (logandc2 hi (gen-ge-hi-mask lo hi #xA0)))
                              (m-a0-bf (logandc2 m-cont m809f))
                              (sh-plain (logandc2 sh-l3 (logior sh-e0 sh-ed))))
                         (setf ok3-2nd (logior (logand sh-e0 m-a0-bf)
                                               (logand sh-ed m809f)
                                               (logand sh-plain m-cont))))))
                 (setf end3 (logand m-cont ,(sh1-80 'ok3-2nd 4))))
               (unless (and (zerop m-ge-f0) (zerop (logand ,p #x3E0)))
                 (let* ((m-ge-f5 (gen-ge-hi-mask lo hi #xF5))
                        (l4 (logxor m-ge-f0 m-ge-f5))
                        (f0 (logandc2 l4 (gen-ge-hi-mask lo hi #xF1)))
                        (f4 (logand l4 (gen-ge-hi-mask lo hi #xF4)))
                        (sh-l4 ,(sh1-80 'l4 5))
                        (sh-f0 ,(sh1-80 'f0 6))
                        (sh-f4 ,(sh1-80 'f4 7))
                        (m808f (logandc2 hi (gen-ge-hi-mask lo hi #x90)))
                        (m-90-bf (logandc2 m-cont m808f))
                        (sh-plain (logandc2 sh-l4 (logior sh-f0 sh-f4))))
                   (setf m-lead4 l4 m-f0 f0 m-f4 f4
                         ok4-2nd (logior (logand sh-f0 m-90-bf)
                                         (logand sh-f4 m808f)
                                         (logand sh-plain m-cont))
                         ok4-3rd (logand m-cont ,(sh1-80 'ok4-2nd 8))
                         end4 (logand m-cont ,(sh1-80 'ok4-3rd 9)))))
               (let ((valid-end (logior m-ascii end2 end3 end4))
                     (next-state
                       (logior (ash m-lead2 -63)
                               (ash (ash m-lead3 -63) 1)
                               (ash (ash m-e0 -63) 2)
                               (ash (ash m-ed -63) 3)
                               (ash (ash ok3-2nd -63) 4)
                               (ash (ash m-lead4 -63) 5)
                               (ash (ash m-f0 -63) 6)
                               (ash (ash m-f4 -63) 7)
                               (ash (ash ok4-2nd -63) 8)
                               (ash (ash ok4-3rd -63) 9))))
                 (declare (type (unsigned-byte 64) valid-end)
                          (type (unsigned-byte 10) next-state))
                 (values (sb-c::%primitive conslib.common::fpopcount-boxed
                                           valid-end)
                         next-state))))))))

;;; swar.cl ends here
