;;; api.cl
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

;;; Commentary:

;;; Pure encode/decode per encoding. Encoders return byte-vectors (all
;;; ASCII); decoders take cleaned byte-vectors and signal INVALID-INPUT on
;;; any inconsistency.

;;; Code:

(in-package :basenc)

(declaim (optimize (speed 3) (safety 1)))

;;; ---------------------------------------------------------------------------
;;; Base64 family

(defun encode-base64-generic (input alphabet)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (simple-array (unsigned-byte 8) (*)) alphabet))
  (let* ((n (length input))
         (n-groups (ceiling n 3))
         (out (make-array (* n-groups 4) :element-type '(unsigned-byte 8))))
    (loop for i from 0 below n by 3
          for j from 0 by 4
          do (let* ((remaining (- n i))
                    (b0 (aref input i))
                    (b1 (if (>= remaining 2) (aref input (1+ i)) 0))
                    (b2 (if (>= remaining 3) (aref input (+ i 2)) 0))
                    (val (+ (* b0 65536) (* b1 256) b2)))
               (setf (aref out j)          (aref alphabet (ldb (byte 6 18) val))
                     (aref out (1+ j))     (aref alphabet (ldb (byte 6 12) val))
                     (aref out (+ j 2))    (if (>= remaining 2)
                                               (aref alphabet (ldb (byte 6 6) val))
                                               (char-code #\=))
                     (aref out (+ j 3))    (if (>= remaining 3)
                                               (aref alphabet (ldb (byte 6 0) val))
                                               (char-code #\=)))))
    out))

(defun encode-base64 (input)
  (encode-base64-generic input +base64-alphabet-bytes+))

(defun encode-base64url (input)
  (encode-base64-generic input +base64url-alphabet-bytes+))

(defun decode-base64-generic (input table)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (stripped n))
    ;; Strip trailing '=' (padding)
    (loop while (and (plusp stripped)
                     (= (aref input (1- stripped)) 61))
          do (decf stripped))
    ;; Reject '=' in the middle
    (dotimes (i stripped)
      (when (= (aref input i) 61)
        (error 'invalid-input)))
    (let ((rem (mod stripped 4)))
      (when (= rem 1)
        (error 'invalid-input))
      (let* ((n-bytes (+ (* 3 (floor stripped 4))
                         (case rem (0 0) (2 1) (3 2))))
             (out (make-array n-bytes :element-type '(unsigned-byte 8)))
             (out-pos 0))
        (loop for i from 0 below stripped by 4
              for remaining = (- stripped i)
              do (let ((b0 (aref table (aref input i)))
                       (b1 (aref table (aref input (1+ i))))
                       (b2 (if (>= remaining 3) (aref table (aref input (+ i 2))) 0))
                       (b3 (if (>= remaining 4) (aref table (aref input (+ i 3))) 0)))
                   (when (or (minusp b0) (minusp b1) (minusp b2) (minusp b3))
                     (error 'invalid-input))
                   (setf (aref out out-pos) (logior (ash b0 2) (ash b1 -4)))
                   (incf out-pos)
                   (when (>= remaining 3)
                     (setf (aref out out-pos) (logand #xFF (logior (ash b1 4) (ash b2 -2))))
                     (incf out-pos))
                   (when (>= remaining 4)
                     (setf (aref out out-pos) (logand #xFF (logior (ash b2 6) b3)))
                     (incf out-pos))))
        out))))

(defun decode-base64 (input)
  (decode-base64-generic input +base64-decode-table+))

(defun decode-base64url (input)
  (decode-base64-generic input +base64url-decode-table+))

;;; ---------------------------------------------------------------------------
;;; Base32 family

(defun encode-base32-generic (input alphabet)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (simple-array (unsigned-byte 8) (*)) alphabet))
  (let* ((n (length input))
         (n-blocks (ceiling n 5))
         (out (make-array (* n-blocks 8) :element-type '(unsigned-byte 8)))
         (out-pos 0)
         (acc 0)
         (bits 0))
    (dotimes (i n)
      (setf acc (logior (ash acc 8) (aref input i)))
      (incf bits 8)
      (loop while (>= bits 5)
            do (decf bits 5)
               (setf (aref out out-pos)
                     (aref alphabet (logand #x1F (ash acc (- bits)))))
               (incf out-pos)))
    ;; Leftover bits (0-4) — left-justify into a final 5-bit group.
    (when (plusp bits)
      (setf (aref out out-pos)
            (aref alphabet (logand #x1F (ash acc (- 5 bits)))))
      (incf out-pos))
    ;; Pad remaining with '='
    (loop while (< out-pos (length out))
          do (setf (aref out out-pos) (char-code #\=))
             (incf out-pos))
    out))

(defun encode-base32 (input)
  (encode-base32-generic input +base32-alphabet-bytes+))

(defun encode-base32hex (input)
  (encode-base32-generic input +base32hex-alphabet-bytes+))

(defun decode-base32-generic (input table)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (stripped n))
    (loop while (and (plusp stripped)
                     (= (aref input (1- stripped)) 61))
          do (decf stripped))
    (dotimes (i stripped)
      (when (= (aref input i) 61)
        (error 'invalid-input)))
    (let ((rem (mod stripped 8)))
      (unless (member rem '(0 2 4 5 7))
        (error 'invalid-input))
      (let* ((n-bytes (+ (* 5 (floor stripped 8))
                         (case rem (0 0) (2 1) (4 2) (5 3) (7 4))))
             (out (make-array n-bytes :element-type '(unsigned-byte 8)))
             (out-pos 0)
             (acc 0)
             (bits 0))
        (dotimes (i stripped)
          (let ((idx (aref table (aref input i))))
            (when (minusp idx) (error 'invalid-input))
            (setf acc (logior (ash acc 5) idx))
            (incf bits 5)
            (when (>= bits 8)
              (decf bits 8)
              (setf (aref out out-pos) (logand #xFF (ash acc (- bits))))
              (incf out-pos))))
        out))))

(defun decode-base32 (input)
  (decode-base32-generic input +base32-decode-table+))

(defun decode-base32hex (input)
  (decode-base32-generic input +base32hex-decode-table+))

;;; ---------------------------------------------------------------------------
;;; Base16

(defun encode-base16 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (out (make-array (* n 2) :element-type '(unsigned-byte 8))))
    (dotimes (i n)
      (let ((b (aref input i)))
        (setf (aref out (* i 2))     (aref +base16-alphabet-bytes+ (ash b -4))
              (aref out (1+ (* i 2))) (aref +base16-alphabet-bytes+ (logand b #x0F)))))
    out))

(defun decode-base16 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let ((n (length input)))
    (when (oddp n) (error 'invalid-input))
    (let ((out (make-array (floor n 2) :element-type '(unsigned-byte 8))))
      (loop for i from 0 below n by 2 for j from 0
            do (let ((hi (aref +base16-decode-table+ (aref input i)))
                     (lo (aref +base16-decode-table+ (aref input (1+ i)))))
                 (when (or (minusp hi) (minusp lo)) (error 'invalid-input))
                 (setf (aref out j) (logior (ash hi 4) lo))))
      out)))

;;; ---------------------------------------------------------------------------
;;; Base2

(defun encode-base2msbf (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (out (make-array (* n 8) :element-type '(unsigned-byte 8)))
         (pos 0))
    (dotimes (i n)
      (let ((b (aref input i)))
        (loop for bit from 7 downto 0
              do (setf (aref out pos) (if (logbitp bit b) 49 48))
                 (incf pos))))
    out))

(defun encode-base2lsbf (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (out (make-array (* n 8) :element-type '(unsigned-byte 8)))
         (pos 0))
    (dotimes (i n)
      (let ((b (aref input i)))
        (loop for bit from 0 to 7
              do (setf (aref out pos) (if (logbitp bit b) 49 48))
                 (incf pos))))
    out))

(defun %decode-base2 (input msb-first-p)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let ((n (length input)))
    (unless (zerop (mod n 8)) (error 'invalid-input))
    (let ((out (make-array (floor n 8) :element-type '(unsigned-byte 8))))
      (dotimes (i (floor n 8))
        (let ((byte 0))
          (dotimes (k 8)
            (let ((c (aref input (+ (* i 8) k))))
              (case c
                (48 nil)
                (49 (let ((bit-pos (if msb-first-p (- 7 k) k)))
                      (setf byte (logior byte (ash 1 bit-pos)))))
                (t (error 'invalid-input)))))
          (setf (aref out i) byte)))
      out)))

(defun decode-base2msbf (input) (%decode-base2 input t))
(defun decode-base2lsbf (input) (%decode-base2 input nil))

;;; ---------------------------------------------------------------------------
;;; Z85

(defun encode-z85 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let ((n (length input)))
    (unless (zerop (mod n 4))
      (error 'invalid-input
             :message "invalid input (length must be multiple of 4 characters)"))
    (let* ((out (make-array (* 5 (floor n 4)) :element-type '(unsigned-byte 8)))
           (pos 0))
      (loop for i from 0 below n by 4
            do (let* ((val (+ (* (aref input i)       (expt 256 3))
                              (* (aref input (+ i 1)) (expt 256 2))
                              (* (aref input (+ i 2)) 256)
                              (aref input (+ i 3))))
                      (v val))
                 (loop for j from 4 downto 0
                       do (setf (aref out (+ pos j))
                                (aref +z85-alphabet-bytes+ (mod v 85)))
                          (setf v (floor v 85)))
                 (incf pos 5)))
      out)))

(defun decode-z85 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let ((n (length input)))
    (unless (zerop (mod n 5)) (error 'invalid-input))
    (let* ((out (make-array (* 4 (floor n 5)) :element-type '(unsigned-byte 8)))
           (pos 0))
      (dotimes (i (floor n 5))
        (let ((val 0))
          (dotimes (k 5)
            (let ((idx (aref +z85-full-decode-table+
                             (aref input (+ (* i 5) k)))))
              (when (minusp idx) (error 'invalid-input))
              (setf val (+ (* val 85) idx))))
          (when (>= val (expt 2 32))
            (error 'invalid-input))
          (setf (aref out pos)      (ldb (byte 8 24) val)
                (aref out (+ pos 1)) (ldb (byte 8 16) val)
                (aref out (+ pos 2)) (ldb (byte 8 8) val)
                (aref out (+ pos 3)) (ldb (byte 8 0) val))
          (incf pos 4)))
      out)))

;;; ---------------------------------------------------------------------------
;;; Base58

(defun encode-base58 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (leading-zeros (loop for i below n
                              while (zerop (aref input i))
                              count t))
         (num (let ((acc 0))
                (loop for i from leading-zeros below n
                      do (setf acc (+ (* acc 256) (aref input i))))
                acc))
         (digits nil))
    (loop while (plusp num)
          do (multiple-value-bind (q r) (floor num 58)
               (push (aref +base58-alphabet-bytes+ r) digits)
               (setf num q)))
    (concatenate '(vector (unsigned-byte 8))
                 (make-array leading-zeros :element-type '(unsigned-byte 8)
                                           :initial-element 49)   ; '1'
                 (coerce digits '(vector (unsigned-byte 8))))))

(defun decode-base58 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let* ((n (length input))
         (leading-ones (loop for i below n
                             while (= (aref input i) 49)
                             count t))
         (num (let ((acc 0))
                (loop for i from leading-ones below n
                      do (let ((idx (aref +base58-decode-table+
                                         (aref input i))))
                           (when (minusp idx) (error 'invalid-input))
                           (setf acc (+ (* acc 58) idx))))
                acc))
         (digits nil))
    (loop while (plusp num)
          do (push (logand num #xFF) digits)
             (setf num (ash num -8)))
    (concatenate '(vector (unsigned-byte 8))
                 (make-array leading-ones :element-type '(unsigned-byte 8)
                                          :initial-element 0)
                 (coerce digits '(vector (unsigned-byte 8))))))

;;; ---------------------------------------------------------------------------
;;; Dispatch

(defun encoder-for (encoding-type)
  (ecase encoding-type
    (:base64    #'encode-base64)
    (:base64url #'encode-base64url)
    (:base32    #'encode-base32)
    (:base32hex #'encode-base32hex)
    (:base16    #'encode-base16)
    (:base2msbf #'encode-base2msbf)
    (:base2lsbf #'encode-base2lsbf)
    (:z85       #'encode-z85)
    (:base58    #'encode-base58)))

(defun decoder-for (encoding-type)
  (ecase encoding-type
    (:base64    #'decode-base64)
    (:base64url #'decode-base64url)
    (:base32    #'decode-base32)
    (:base32hex #'decode-base32hex)
    (:base16    #'decode-base16)
    (:base2msbf #'decode-base2msbf)
    (:base2lsbf #'decode-base2lsbf)
    (:z85       #'decode-z85)
    (:base58    #'decode-base58)))

;;; api.cl ends here
