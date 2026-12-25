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

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Base64 family

(defun encode-base64-generic (input alphabet)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (simple-array (unsigned-byte 8) (*)) alphabet))
  (loop with n = (length input)
        with n-groups = (ceiling n 3)
        with out = (make-array (* n-groups 4) :element-type '(unsigned-byte 8))
        for i from 0 below n by 3
        for j from 0 by 4
        do (let* ((remaining (- n i))
                  (b0 (aref input i))
                  (b1 (if (>= remaining 2) (aref input (1+ i)) 0))
                  (b2 (if (>= remaining 3) (aref input (+ i 2)) 0))
                  (val (+ (* b0 65536) (* b1 256) b2)))
             (setf (aref out j)       (aref alphabet (ldb (byte 6 18) val))
                   (aref out (1+ j))  (aref alphabet (ldb (byte 6 12) val))
                   (aref out (+ j 2)) (if (>= remaining 2)
                                          (aref alphabet (ldb (byte 6 6) val))
                                          (char-code #\=))
                   (aref out (+ j 3)) (if (>= remaining 3)
                                          (aref alphabet (ldb (byte 6 0) val))
                                          (char-code #\=))))
        finally (return out)))

;;; ENCODE-BASE64-GENERIC above is the plain array encoder, kept as the
;;; reference the kernels are tested against.  These two go through the
;;; (possibly SIMD) kernels of kernels/base64-encode.cl.
(defun encode-base64-array (input url)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (optimize (speed 3) (safety 1))
           (inline encode-base64-generic-sap
                   #+avx512vbmi encode-base64-avx512-sap))
  (let* ((n (length input))
         (out (make-array (* 4 (the fixnum (ceiling n 3)))
                          :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (input out)
      (kernel-call encode-base64 +best-implementation+
                   (sb-sys:vector-sap input) n (sb-sys:vector-sap out) url))
    out))

(declaim (inline %encode-base64-into))
(defun %encode-base64-into (input output url start end output-start)
  (declare (type (simple-array (unsigned-byte 8) (*)) input output)
           (type (and fixnum unsigned-byte) start output-start)
           (type (or null (and fixnum unsigned-byte)) end)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note)
           (inline encode-base64-generic-sap
                   #+avx512vbmi encode-base64-avx512-sap))
  (let* ((end (or end (length input)))
         (n (- end start))
         (size (* 4 (the fixnum (ceiling n 3)))))
    (declare (type fixnum end n size))
    (unless (and (<= 0 start end (length input))
                 (<= (+ output-start size) (length output)))
      (error "ENCODE-BASE64-INTO: range [~d, ~d) of ~d input bytes and ~d ~
              output bytes from ~d do not fit"
             start end (length input) size output-start))
    (sb-sys:with-pinned-objects (input output)
      (kernel-call encode-base64 +best-implementation+
                   (sb-sys:sap+ (sb-sys:vector-sap input) start) n
                   (sb-sys:sap+ (sb-sys:vector-sap output) output-start) url))
    size))

(defun encode-base64-into
    (input output &optional url (start 0) end (output-start 0))
  "Encode INPUT[START, END) as base64 (URL-safe if URL) into OUTPUT from
OUTPUT-START on, and return the number of bytes written, 4 * ceil((END - START)
/ 3). No allocation: reuse OUTPUT for repeated calls. Signals an error if
OUTPUT is too short. INPUT and OUTPUT must be (SIMPLE-ARRAY (UNSIGNED-BYTE 8)
(*)).

A call is compiled in line, the encoder included, so that no argument parsing,
boxing or call is left between the caller and the kernel; declare the function
NOTINLINE where that code size is not wanted."
  (%encode-base64-into input output url start end output-start))

(define-compiler-macro encode-base64-into (input output
                                           &optional url (start 0) end
                                           (output-start 0))
  `(%encode-base64-into ,input ,output ,url ,start ,end ,output-start))

(defun encode-base64 (input)
  (encode-base64-array input nil))

(defun encode-base64url (input)
  (encode-base64-array input t))


;;; Base32 family

(defun encode-base32-generic (input alphabet)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (simple-array (unsigned-byte 8) (*)) alphabet))
  (let* ((n (length input))
         (n-blocks (ceiling n 5))
         (out (make-array (* n-blocks 8)
                          :element-type '(unsigned-byte 8)))
         (out-pos 0)
         (acc 0)
         (bits 0))
    (declare (type fixnum out-pos)
             (type (unsigned-byte 16) acc)
             (type (integer 0 20) bits))
    (dotimes (i n)
      (setf acc (logand #xFFFF (logior (ash acc 8) (aref input i))))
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

(defun encode-base32-array (input hex)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (optimize (speed 3) (safety 1))
           (inline encode-base32-generic-sap
                   #+avx512vbmi encode-base32-avx512-sap))
  (let* ((n (length input))
         (out (make-array (* 8 (the fixnum (ceiling n 5)))
                          :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (input out)
      (kernel-call encode-base32 +best-implementation+
                   (sb-sys:vector-sap input) n (sb-sys:vector-sap out) hex))
    out))

(defun encode-base32 (input)
  (encode-base32-array input nil))

(defun encode-base32hex (input)
  (encode-base32-array input t))


;;; Base16

(defun encode-base16 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (optimize (speed 3) (safety 1))
           (inline encode-base16-generic-sap
                   #+avx512vbmi encode-base16-avx512-sap))
  (let* ((n (length input))
         (out (make-array (* n 2) :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (input out)
      (kernel-call encode-base16 +best-implementation+
                   (sb-sys:vector-sap input) n (sb-sys:vector-sap out)))
    out))

;;; Base2

(defun %encode-base2 (input msb-first)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (optimize (speed 3) (safety 1))
           (inline encode-base2-generic-sap
                   #+avx512vbmi encode-base2-avx512-sap))
  ;; The vector kernel takes raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (out (make-array (* n 8) :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (input out)
      (kernel-call encode-base2 +best-implementation+
                   (sb-sys:vector-sap input) n (sb-sys:vector-sap out)
                   msb-first))
    out))

(defun encode-base2msbf (input)
  (%encode-base2 input t))

(defun encode-base2lsbf (input)
  (%encode-base2 input nil))


;;; Z85

(defun encode-z85 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  ;; Raw buffer pointer handed to kernel SAP wrapper.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length input)))
    (unless (zerop (mod n 4))
      (error 'invalid-input
             :message (format nil "invalid input (length must be ~
                                   multiple of 4 characters)")))
    (let ((out (make-array (* 5 (floor n 4))
                           :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (input out)
        (encode-z85-sap (sb-sys:vector-sap input) n (sb-sys:vector-sap out)))
      out)))


;;; Base58

(defun encode-base58 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  ;; The count of zero bytes is a boxed word to the vector functions.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (zeros (or (position-if-not #'zerop input) n)))
    (if (= zeros n)
        (make-array n :element-type '(unsigned-byte 8)
                      :initial-element (char-code #\1))
        (%encode-base58-mpn input zeros))))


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
