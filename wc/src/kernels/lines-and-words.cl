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


;;; Generic implementation

(def-swar-kernel count-lines-and-words-ascii (sap size init-in-word) :lines t
                 :words t)

(def-utf8-word-swar-kernel count-lines-and-words-utf8 :lines t)


;;; AVX2 implementation

#+wc-avx2
(defun count-lines-and-words-ascii-avx2 (sap size init-in-word)
  (declare (type fixnum size)
           (type bit init-in-word)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((loop-end (logandc2 size 127))
        (prev-in-word init-in-word)
        (any-event 0)
        (starts-with-vis 0)
        (lines 0)
        (words 0)
        (v0  (u8.32 #x00))
        (v9  (u8.32 9))
        (v4  (u8.32 4))
        (v10 (u8.32 #x0A))
        (v32 (u8.32 32))
        (v33 (u8.32 33))
        (v93 (u8.32 93)))
    (declare (type fixnum loop-end lines words)
             (type bit prev-in-word any-event starts-with-vis)
             (type u8.32 v0 v9 v4 v10 v32 v33 v93))
    (macrolet ((chunk (off)
                 `(let* ((c (u8.32-sap-ref sap (+ i ,off)))
                         (ws (ws-bits-32 c v0 v9 v4 v32))
                         (vis (vis-bits-32 c v0 v33 v93))
                         (lm (u8.32-movemask (u8.32= c v10))))
                    (incf lines (fpopcount lm))
                    (step-3state-32! ws vis prev-in-word words
                                     any-event starts-with-vis))))
      (loop for i of-type fixnum from 0 below loop-end by 128 do
        (chunk 0)
        (chunk 32)
        (chunk 64)
        (chunk 96)))
    (loop for j of-type fixnum from loop-end below size
          for byte of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap j)
          do (when (= byte 10) (incf lines))
             (ascii-word-step! byte words prev-in-word
                               any-event starts-with-vis))
    (values lines words nil prev-in-word any-event starts-with-vis)))

#+wc-avx2
(def-utf8-word-avx2-kernel count-lines-and-words-utf8-avx2 :lines t)

#-wc-avx2
(progn
  (defun count-lines-and-words-ascii-avx2 (sap size init-in-word)
    (count-lines-and-words-ascii sap size init-in-word))
  (defun count-lines-and-words-utf8-avx2
      (sap size init-in-word &optional (init-state 0) (posixly-correct nil))
    (count-lines-and-words-utf8 sap size init-in-word init-state
                                posixly-correct)))


;;; AVX-512 implementation

#+wc-avx512
(progn
  (defun count-lines-and-words-512 (sap size init-in-word)
    (declare (type fixnum size)
             (type bit init-in-word)
             (type sb-sys:system-area-pointer sap)
             (optimize (speed 3) (safety 1)))
    (let ((loop-end (logandc2 size 511))
          (ws-lut +ws-lut+)
          (lf-vec +lf-vec+)
          (v33 +ascii-33-vec+)
          (v93 +ascii-93-vec+)
          (prev-in-word init-in-word)
          (any-event 0)
          (starts-with-vis 0)
          (la0 0) (la1 0) (la2 0) (la3 0)
          (words 0))
      (declare (type fixnum loop-end)
               (type avx512bw:u8.64 ws-lut lf-vec v33 v93)
               (type bit prev-in-word any-event starts-with-vis)
               (type (unsigned-byte 62) la0 la1 la2 la3 words))
      (macrolet ((chunk (offset la)
                   `(let* ((c (avx512bw:u8.64-sap-ref sap (+ i ,offset)))
                           (ws-mask (ws-bits-512 c ws-lut))
                           (vis-mask (vis-bits-512 c v33 v93))
                           (lf-mask (line-bits-512 c lf-vec)))
                      (incf ,la (popcount64 lf-mask))
                      (step-3state-64! ws-mask vis-mask prev-in-word words
                                       any-event starts-with-vis))))
        (loop for i of-type fixnum from 0 below loop-end by 512 do
          (chunk 0   la0)
          (chunk 64  la1)
          (chunk 128 la2)
          (chunk 192 la3)
          (chunk 256 la0)
          (chunk 320 la1)
          (chunk 384 la2)
          (chunk 448 la3)))
      (let ((lines (+ la0 la1 la2 la3)))
        (declare (type (unsigned-byte 64) lines))
        (loop for j of-type fixnum from loop-end below size
              for byte of-type (unsigned-byte 8) = (sb-sys:sap-ref-8 sap j)
              do (when (= byte 10) (incf lines))
                 (ascii-word-step! byte words prev-in-word
                                   any-event starts-with-vis))
        (values (the fixnum lines) (the fixnum words) nil
                prev-in-word any-event starts-with-vis))))

  (def-utf8-word-avx512-kernel count-lines-and-words-utf8-avx512 :lines t)

  (defun count-lines-and-words-ascii-avx512 (sap size init-in-word)
    (count-lines-and-words-512 sap size init-in-word)))

;;; kernels/lines-and-words.cl ends here
