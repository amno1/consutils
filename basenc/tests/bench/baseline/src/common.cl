;;; common.cl
;;; Copyright (C) 2026  Arthur Miller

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

;;; Code:

(in-package :basenc)

(defvar *program-name* "basenc")

;;; ---------------------------------------------------------------------------
;;; Encodings, alphabets, lookup tables

(defparameter +all-encodings+
  '(:base64 :base64url :base32 :base32hex :base16
    :base2msbf :base2lsbf :z85 :base58))

(defparameter +base64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defparameter +base64url-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")

(defparameter +base32-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567")

(defparameter +base32hex-alphabet+
  "0123456789ABCDEFGHIJKLMNOPQRSTUV")

(defparameter +base16-alphabet+
  "0123456789ABCDEF")

(defparameter +base2-alphabet+ "01")

(defparameter +z85-alphabet+
  "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ.-:+=^!/*?&<>()[]{}@%$#")

(defparameter +base58-alphabet+
  "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz")

;;; Precomputed byte-vector versions, used by the encoders.
(defun alphabet-bytes (alphabet)
  (let ((v (make-array (length alphabet) :element-type '(unsigned-byte 8))))
    (loop for c across alphabet for i from 0
          do (setf (aref v i) (char-code c)))
    v))

(defparameter +base64-alphabet-bytes+    (alphabet-bytes +base64-alphabet+))
(defparameter +base64url-alphabet-bytes+ (alphabet-bytes +base64url-alphabet+))
(defparameter +base32-alphabet-bytes+    (alphabet-bytes +base32-alphabet+))
(defparameter +base32hex-alphabet-bytes+ (alphabet-bytes +base32hex-alphabet+))
(defparameter +base16-alphabet-bytes+    (alphabet-bytes +base16-alphabet+))
(defparameter +z85-alphabet-bytes+       (alphabet-bytes +z85-alphabet+))
(defparameter +base58-alphabet-bytes+    (alphabet-bytes +base58-alphabet+))

;;; 256-entry lookup tables: table[c] = alphabet index of byte c, or -1.
(defun make-decode-table (alphabet)
  (let ((table (make-array 256 :initial-element -1)))
    (loop for c across alphabet for i from 0
          do (setf (aref table (char-code c)) i))
    table))

(defun make-base16-decode-table ()
  (let ((table (make-array 256 :initial-element -1)))
    (loop for c across +base16-alphabet+ for i from 0
          do (setf (aref table (char-code c)) i))
    (loop for c across "abcdef" for i from 10
          do (setf (aref table (char-code c)) i))
    table))

(defparameter +base64-decode-table+    (make-decode-table +base64-alphabet+))
(defparameter +base64url-decode-table+ (make-decode-table +base64url-alphabet+))
(defparameter +base32-decode-table+    (make-decode-table +base32-alphabet+))
(defparameter +base32hex-decode-table+ (make-decode-table +base32hex-alphabet+))
(defparameter +base16-decode-table+    (make-base16-decode-table))
(defparameter +base2-decode-table+     (make-decode-table +base2-alphabet+))
(defparameter +z85-full-decode-table+  (make-decode-table +z85-alphabet+))
(defparameter +base58-decode-table+    (make-decode-table +base58-alphabet+))

;;; ---------------------------------------------------------------------------
;;; Per-encoding metadata

(defun encoding-decode-table (encoding-type)
  (ecase encoding-type
    (:base64    +base64-decode-table+)
    (:base64url +base64url-decode-table+)
    (:base32    +base32-decode-table+)
    (:base32hex +base32hex-decode-table+)
    (:base16    +base16-decode-table+)
    (:base2msbf +base2-decode-table+)
    (:base2lsbf +base2-decode-table+)
    (:z85       +z85-full-decode-table+)
    (:base58    +base58-decode-table+)))

(defun encoding-has-padding-p (encoding-type)
  (member encoding-type '(:base64 :base64url :base32 :base32hex)))

;;; ---------------------------------------------------------------------------
;;; Error condition

(define-condition invalid-input (error)
  ((message :initarg :message
            :initform "invalid input"
            :reader invalid-input-message))
  (:report (lambda (c s) (write-string (invalid-input-message c) s))))

;;; ---------------------------------------------------------------------------
;;; Block size for streaming encode (matches C's ENC_BLOCKSIZE).
;;; Must be a multiple of 3 (base64), 5 (base32), 4 (z85), 8 (base2).

(defconstant +enc-block-size+ (* 1024 3 10))   ; 30720

;;; common.cl ends here
