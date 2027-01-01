;;; kernels/lines-words-and-chars.cl
;;; Copyright (C) 2026  Arthur Miller
;;; Lines, words, and characters combined counting kernels
;;; (Generic, AVX2, AVX-512).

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

(def-swar-kernel count-lines-words-and-chars-ascii
    (sap size init-in-word &optional (posixly-correct nil))
  :lines t :words t :chars t)

(def-utf8-word-swar-kernel count-lines-words-and-chars-utf8
  :lines t :chars t)

(defun count-lines-words-and-chars-utf8-strict
    (sap size init-in-word &optional (init-utf8-state 0) (posixly-correct nil))
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum size)
           (type bit init-in-word)
           (type (unsigned-byte 24) init-utf8-state)
           (type boolean posixly-correct))
  (count-lines-words-and-chars-utf8 sap size init-in-word init-utf8-state
                                    posixly-correct))


;;; AVX2 implementation

#+wc-avx2
(def-utf8-word-avx2-kernel count-lines-words-and-chars-utf8-avx2
  :lines t :chars t)

#+wc-avx2
(defun count-lines-words-and-chars-utf8-strict-avx2
    (sap size init-in-word &optional (init-utf8-state 0) (posixly-correct nil))
  (declare (type fixnum size)
           (type bit init-in-word)
           (type (unsigned-byte 24) init-utf8-state)
           (type boolean posixly-correct)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (count-lines-words-and-chars-utf8-avx2 sap size init-in-word init-utf8-state
                                         posixly-correct))

#-wc-avx2
(progn
  (defun count-lines-words-and-chars-ascii-avx2
      (sap size init-in-word &optional (posixly-correct nil))
    (count-lines-words-and-chars-ascii sap size init-in-word posixly-correct))
  (defun count-lines-words-and-chars-utf8-avx2
      (sap size init-in-word &optional (init-utf8-state 0)
           (posixly-correct nil))
    (count-lines-words-and-chars-utf8 sap size init-in-word init-utf8-state
                                      posixly-correct))
  (defun count-lines-words-and-chars-utf8-strict-avx2
      (sap size init-in-word &optional (init-utf8-state 0)
           (posixly-correct nil))
    (count-lines-words-and-chars-utf8-strict sap size init-in-word
                                             init-utf8-state posixly-correct)))

#+wc-avx2
(defun count-lines-words-and-chars-ascii-avx2
    (sap size init-in-word &optional (posixly-correct nil))
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum size)
           (type bit init-in-word)
           (type boolean posixly-correct)
           (optimize (speed 3) (safety 1)))
  (multiple-value-bind (lines words _ end any first)
      (count-lines-and-words-ascii-avx2 sap size init-in-word
                                        posixly-correct)
    (declare (ignore _))
    (values lines words size end any first)))


;;; AVX-512 implementation

#+wc-avx512
(def-utf8-word-avx512-kernel count-lines-words-and-chars-utf8-avx512
  :lines t :chars t)

#+wc-avx512
(defun count-lines-words-and-chars-utf8-strict-avx512
    (sap size init-in-word &optional (init-utf8-state 0) (posixly-correct nil))
  (declare (type fixnum size)
           (type bit init-in-word)
           (type (unsigned-byte 24) init-utf8-state)
           (type boolean posixly-correct)
           (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (count-lines-words-and-chars-utf8-avx512 sap size init-in-word
                                           init-utf8-state posixly-correct))

#+wc-avx512
(defun count-lines-words-and-chars-ascii-avx512
    (sap size init-in-word &optional (posixly-correct nil))
  (multiple-value-bind (lines words chars end any first)
      (count-lines-and-words-512 sap size init-in-word posixly-correct)
    (declare (ignore chars))
    (values lines words size end any first)))

;;; kernels/lines-words-and-chars.cl ends here
