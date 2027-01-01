;;; kernels/lines-and-words.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Lines and words combined counting kernels (Generic, AVX2, AVX-512).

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


;;; Generic SWAR implementation

(def-swar-kernel count-lines-and-words-ascii
    (sap size init-in-word &optional (posixly-correct nil)) :lines t :words t)

(def-utf8-word-swar-kernel count-lines-and-words-utf8 :lines t)


;;; AVX2 implementation

#+wc-avx2
(defun count-lines-and-words-ascii-avx2
    (sap size init-in-word &optional (posixly-correct nil))
  (declare (type fixnum size)
           (type bit init-in-word)
           (type boolean posixly-correct)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (loop with nbsp of-type (unsigned-byte 8) = (c-nbsp posixly-correct)
        with loop-end of-type fixnum = (logandc2 size 127)
        with v0 of-type u8.32 = (u8.32 0)
        with v4 of-type u8.32 = (u8.32 4)
        with v9 of-type u8.32 = (u8.32 9)
        with v10 of-type u8.32 = (u8.32 10)
        with v32 of-type u8.32 = (u8.32 32)
        with vnbsp of-type u8.32 = (u8.32 nbsp)
        with prev of-type u8.32 = (u8.32 (if (zerop init-in-word) #xFF 0))
        with word-sum of-type u64.4 = (u64.4 0)
        with line-sum of-type u64.4 = (u64.4 0)
        for i of-type fixnum from 0 below loop-end by 128
        do (macrolet ((chunk (off)
                        `(let* ((c (u8.32-sap-ref sap (+ i ,off)))
                                (ws (c-ws-32 c v0 v4 v9 v32 vnbsp)))
                           (add-lanes! line-sum (u8.32= c v10) v0)
                           (add-lanes! word-sum (c-starts-32 ws prev) v0)
                           (setf prev ws))))
             (chunk 0)
             (chunk 32)
             (chunk 64)
             (chunk 96))
        finally (return
                  (c-word-tail sap loop-end size nbsp (sum-lanes word-sum)
                               (if (logbitp 31 (u8.32-movemask prev)) 0 1)
                               (sum-lanes line-sum)))))

#+wc-avx2
(def-utf8-word-avx2-kernel count-lines-and-words-utf8-avx2 :lines t)

#-wc-avx2
(progn
  (defun count-lines-and-words-ascii-avx2
      (sap size init-in-word &optional (posixly-correct nil))
    (count-lines-and-words-ascii sap size init-in-word posixly-correct))
  (defun count-lines-and-words-utf8-avx2
      (sap size init-in-word &optional (init-state 0) (posixly-correct nil))
    (count-lines-and-words-utf8 sap size init-in-word init-state
                                posixly-correct)))


;;; AVX-512 implementation

#+wc-avx512
(progn
  (defun count-lines-and-words-512
      (sap size init-in-word &optional (posixly-correct nil))
    (declare (type fixnum size)
             (type bit init-in-word)
             (type boolean posixly-correct)
             (type sb-sys:system-area-pointer sap)
             (optimize (speed 3) (safety 1)))
    (loop with nbsp of-type (unsigned-byte 8) = (c-nbsp posixly-correct)
          with loop-end of-type fixnum = (logandc2 size 511)
          with ws-lut of-type avx512bw:u8.64 = +ws-lut+
          with lf-vec of-type avx512bw:u8.64 = +lf-vec+
          with vnbsp of-type avx512bw:u8.64 = (avx512bw:u8.64 nbsp)
          with prev-ws of-type bit = (logxor init-in-word 1)
          with words of-type (unsigned-byte 62) = 0
          with la0 of-type (unsigned-byte 62) = 0
          with la1 of-type (unsigned-byte 62) = 0
          with la2 of-type (unsigned-byte 62) = 0
          with la3 of-type (unsigned-byte 62) = 0
          for i of-type fixnum from 0 below loop-end by 512
          do (macrolet ((chunk (off la)
                          `(let* ((c (avx512bw:u8.64-sap-ref sap (+ i ,off)))
                                  (ws (c-ws-64 c ws-lut vnbsp)))
                             (declare (type (unsigned-byte 64) ws))
                             (incf ,la (popcount64 (line-bits-512 c lf-vec)))
                             (incf words (popcount64 (c-starts-64 ws prev-ws)))
                             (setf prev-ws (ash ws -63)))))
               (chunk 0 la0)
               (chunk 64 la1)
               (chunk 128 la2)
               (chunk 192 la3)
               (chunk 256 la0)
               (chunk 320 la1)
               (chunk 384 la2)
               (chunk 448 la3))
          finally (return
                    (c-word-tail sap loop-end size nbsp words
                                 (logxor prev-ws 1) (+ la0 la1 la2 la3)))))

  (def-utf8-word-avx512-kernel count-lines-and-words-utf8-avx512 :lines t)

  (defun count-lines-and-words-ascii-avx512
      (sap size init-in-word &optional (posixly-correct nil))
    (count-lines-and-words-512 sap size init-in-word posixly-correct)))

;;; kernels/lines-and-words.cl ends here
