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

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *program-name* "basenc")

(defstruct (basenc-config (:copier nil))
  (action :run :type (member :run :help :version))
  (mode :basenc :type (member :base64 :base32 :basenc))
  (decode nil :type boolean)
  (ignore-garbage nil :type boolean)
  (wrap-column 76 :type (integer 0 #.most-positive-fixnum))
  (encoding-type nil :type (or null keyword))
  (infile "-" :type string))

(defun mode-default-encoding (mode)
  (ecase mode
    (:base64 :base64)
    (:base32 :base32)
    (:basenc nil)))


;;; Encodings, alphabets, lookup tables

(declaim (type cstring +base64-alphabet+ +base64url-alphabet+ +base32-alphabet+
               +base32hex-alphabet+ +base16-alphabet+ +base2-alphabet+
               +z85-alphabet+
               +base58-alphabet+))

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
  (concatenate 'string
               "0123456789abcdefghijklmnopqrstuvwxyz"
               "ABCDEFGHIJKLMNOPQRSTUVWXYZ.-:+=^!/*?&<>()[]{}@%$#"))

(defparameter +base58-alphabet+
  "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz")

;;; Precomputed byte-vector versions, used by the encoders.
(defun alphabet-bytes (alphabet)
  (with-cstrings (alphabet)
    (let ((v (make-array (length alphabet) :element-type '(unsigned-byte 8))))
      (loop for c across alphabet for i from 0
            do (setf (aref v i) (char-code c)))
      v)))

(declaim (type (simple-array (unsigned-byte 8) (*))
               +base64-alphabet-bytes+ +base64url-alphabet-bytes+
               +base32-alphabet-bytes+
               +base32hex-alphabet-bytes+ +base16-alphabet-bytes+
               +z85-alphabet-bytes+
               +base58-alphabet-bytes+))
(defparameter +base64-alphabet-bytes+    (alphabet-bytes +base64-alphabet+))
(defparameter +base64url-alphabet-bytes+ (alphabet-bytes +base64url-alphabet+))
(defparameter +base32-alphabet-bytes+    (alphabet-bytes +base32-alphabet+))
(defparameter +base32hex-alphabet-bytes+ (alphabet-bytes +base32hex-alphabet+))
(defparameter +base16-alphabet-bytes+    (alphabet-bytes +base16-alphabet+))
(defparameter +z85-alphabet-bytes+       (alphabet-bytes +z85-alphabet+))
(defparameter +base58-alphabet-bytes+    (alphabet-bytes +base58-alphabet+))

(defun encoding-has-padding-p (encoding-type)
  (case encoding-type
    ((:base64 :base64url :base32 :base32hex) t)))

(define-condition invalid-input (error)
  ((message :initarg :message
            :initform "invalid input"
            :reader invalid-input-message))
  (:report (lambda (c s) (write-string (invalid-input-message c) s))))

;;; Block size for streaming encode (matches C's ENC_BLOCKSIZE).
;;; Must be a multiple of 3 (base64), 5 (base32), 4 (z85), 8 (base2).

(defconstant +enc-block-size+ (* 1024 3 10))   ; 30720

;;; common.cl ends here
