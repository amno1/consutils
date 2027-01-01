;;; kernels/words.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Word counting kernels (Generic, AVX2, AVX-512).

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

(def-swar-kernel count-words-ascii
    (sap size init-in-word &optional (posixly-correct nil)) :words t)

(def-utf8-word-swar-kernel count-words-utf8)


;;; AVX2 implementation

#+wc-avx2
(progn
  (defun count-words-ascii-avx2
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
          with v32 of-type u8.32 = (u8.32 32)
          with vnbsp of-type u8.32 = (u8.32 nbsp)
          with prev of-type u8.32 = (u8.32 (if (zerop init-in-word) #xFF 0))
          with sum of-type u64.4 = (u64.4 0)
          for i of-type fixnum from 0 below loop-end by 128
          do (macrolet ((chunk (off)
                          `(let ((ws (c-ws-32 (u8.32-sap-ref sap (+ i ,off))
                                              v0 v4 v9 v32 vnbsp)))
                             (add-lanes! sum (c-starts-32 ws prev) v0)
                             (setf prev ws))))
               (chunk 0)
               (chunk 32)
               (chunk 64)
               (chunk 96))
          finally (return
                    (c-word-tail sap loop-end size nbsp (sum-lanes sum)
                                 (if (logbitp 31 (u8.32-movemask prev))
                                     0
                                     1)))))

  (def-utf8-word-avx2-kernel count-words-utf8-avx2))

#-wc-avx2
(progn
  (defun count-words-ascii-avx2
      (sap size init-in-word &optional (posixly-correct nil))
    (count-words-ascii sap size init-in-word posixly-correct))
  (defun count-words-utf8-avx2
      (sap size init-in-word &optional (init-state 0) (posixly-correct nil))
    (count-words-utf8 sap size init-in-word init-state posixly-correct)))


;;; AVX-512 implementation

#+wc-avx512
(progn
  (defun count-words-512
      (sap size init-in-word &optional (posixly-correct nil))
    (declare (type fixnum size)
             (type bit init-in-word)
             (type boolean posixly-correct)
             (type sb-sys:system-area-pointer sap)
             (optimize (speed 3) (safety 1)))
    (loop with nbsp of-type (unsigned-byte 8) = (c-nbsp posixly-correct)
          with loop-end of-type fixnum = (logandc2 size 511)
          with ws-lut of-type avx512bw:u8.64 = +ws-lut+
          with vnbsp of-type avx512bw:u8.64 = (avx512bw:u8.64 nbsp)
          with prev-ws of-type bit = (logxor init-in-word 1)
          with words of-type (unsigned-byte 62) = 0
          for i of-type fixnum from 0 below loop-end by 512
          do (macrolet ((chunk (off)
                          `(let ((ws (c-ws-64
                                      (avx512bw:u8.64-sap-ref sap (+ i ,off))
                                      ws-lut vnbsp)))
                             (declare (type (unsigned-byte 64) ws))
                             (incf words (popcount64 (c-starts-64 ws prev-ws)))
                             (setf prev-ws (ash ws -63)))))
               (chunk 0)
               (chunk 64)
               (chunk 128)
               (chunk 192)
               (chunk 256)
               (chunk 320)
               (chunk 384)
               (chunk 448))
          finally (return
                    (c-word-tail sap loop-end size nbsp words
                                 (logxor prev-ws 1)))))

  (defun count-words-ascii-avx512
      (sap size init-in-word &optional (posixly-correct nil))
    (count-words-512 sap size init-in-word posixly-correct))

  (def-utf8-word-avx512-kernel count-words-utf8-avx512))

;;; kernels/words.cl ends here
