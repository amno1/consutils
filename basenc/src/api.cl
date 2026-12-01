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
               (setf (aref out j)       (aref alphabet (ldb (byte 6 18) val))
                     (aref out (1+ j))  (aref alphabet (ldb (byte 6 12) val))
                     (aref out (+ j 2)) (if (>= remaining 2)
                                            (aref alphabet (ldb (byte 6 6) val))
                                            (char-code #\=))
                     (aref out (+ j 3)) (if (>= remaining 3)
                                            (aref alphabet (ldb (byte 6 0) val))
                                            (char-code #\=)))))
    out))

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

(defun encode-base32 (input)
  (encode-base32-generic input +base32-alphabet-bytes+))

(defun encode-base32hex (input)
  (encode-base32-generic input +base32hex-alphabet-bytes+))


;;; Base16

(defun %make-hex-pairs ()
  "For every byte, its two hex digits as one little-endian 16-bit word."
  ;; Run once, while loading.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((table (make-array 256 :element-type '(unsigned-byte 16))))
    (dotimes (b 256 table)
      (setf (aref table b)
            (logior (aref +base16-alphabet-bytes+ (ash b -4))
                    (ash (aref +base16-alphabet-bytes+ (logand b 15)) 8))))))

(declaim (type (simple-array (unsigned-byte 16) (256)) +hex-pairs+))
(sb-ext:define-load-time-global +hex-pairs+ (%make-hex-pairs))

(defun encode-base16 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  ;; Digits are stored through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (out (make-array (* n 2) :element-type '(unsigned-byte 8)))
         (pairs +hex-pairs+))
    (sb-sys:with-pinned-objects (out)
      (let ((sap (sb-sys:vector-sap out)))
        (dotimes (i n)
          (setf (sb-sys:sap-ref-16 sap (* 2 i))
                (aref pairs (aref input i))))))
    out))


;;; Base2

(defun %make-bit-words (msb-first)
  "For every byte, its eight digits as one little-endian word."
  ;; Run once, while loading.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((table (make-array 256 :element-type '(unsigned-byte 64))))
    (dotimes (b 256 table)
      (let ((word 0))
        (dotimes (k 8)
          (let ((digit (if (logbitp (if msb-first (- 7 k) k) b) 49 48)))
            (setf word (logior word (ash digit (* 8 k))))))
        (setf (aref table b) word)))))

(sb-ext:define-load-time-global +bit-words-msb+ (%make-bit-words t))
(sb-ext:define-load-time-global +bit-words-lsb+ (%make-bit-words nil))

(defun %encode-base2 (input words msb-first)
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (simple-array (unsigned-byte 64) (256)) words)
           ;; Only the vector kernel needs the bit order.
           #-avx512vbmi (ignore msb-first))
  ;; The vector kernel takes raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (out (make-array (* n 8) :element-type '(unsigned-byte 8)))
         (done 0))
    (declare (type (and fixnum unsigned-byte) done))
    (sb-sys:with-pinned-objects (input out)
      (let ((sap (sb-sys:vector-sap out)))
        #+avx512vbmi
        (when (and (>= n 8) (eq +best-implementation+ :avx512))
          (setf done (encode-base2-avx512-sap (sb-sys:vector-sap input) n sap
                                              msb-first)))
        (loop for i of-type fixnum from done below n
              do (setf (sb-sys:sap-ref-64 sap (* 8 i))
                       (aref words (aref input i))))))
    out))

(defun encode-base2msbf (input)
  (%encode-base2 input +bit-words-msb+ t))

(defun encode-base2lsbf (input)
  (%encode-base2 input +bit-words-lsb+ nil))


;;; Z85

(defun encode-z85 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let ((n (length input)))
    (unless (zerop (mod n 4))
      (error 'invalid-input
             :message (format nil "invalid input (length must be ~
                                   multiple of 4 characters)")))
    (let* ((out (make-array (* 5 (floor n 4)) :element-type '(unsigned-byte 8)))
           (pos 0))
      (declare (type fixnum pos))
      (loop for i from 0 below n by 4
            do (let* ((val (+ (* (aref input i)       16777216)
                              (* (aref input (+ i 1)) 65536)
                              (* (aref input (+ i 2)) 256)
                              (aref input (+ i 3))))
                      (v val))
                 (declare (type (unsigned-byte 32) val v))
                 (loop for j from 4 downto 0
                       do (multiple-value-bind (q r) (floor v 85)
                            (setf (aref out (+ pos j))
                                  (aref +z85-alphabet-bytes+ r)
                                  v q)))
                 (incf pos 5)))
      out)))


;;; Base58

(defconstant +base58-ten+ (expt 58 10)
  "58^10, the largest power of 58 that is a fixnum.")

(defun %big-number (input start end)
  "The bytes of INPUT from START to END as one big-endian number.  Halving
the range keeps the shifting of a large one cheap."
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (and fixnum unsigned-byte) start end))
  ;; The number is arbitrarily large.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (<= (- end start) 7)
      ;; 256^7 is a fixnum.
      (let ((group 0))
        (declare (type (unsigned-byte 56) group))
        (loop for i of-type fixnum from start below end
              do (setf group (logior (ldb (byte 56 0) (ash group 8))
                                     (aref input i))))
        group)
      (let* ((low (floor (- end start) 2))
             (middle (- end low)))
        (logior (ash (%big-number input start middle) (* 8 low))
                (%big-number input middle end)))))

(defun %put-leaf (num out end width)
  "Write NUM as WIDTH base58 digits, leading ones included, ending at END in
OUT.  WIDTH is a multiple of 10 and NUM is below 58^WIDTH."
  (declare (type (simple-array (unsigned-byte 8) (*)) out)
           (type (and fixnum unsigned-byte) end width))
  ;; The number is arbitrarily large.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; OUT is full of `1' already, so nothing is written once NUM is used up.
  (loop for stop of-type fixnum from end above (- end width) by 10
        until (eql num 0)
        do (multiple-value-bind (q group) (floor num +base58-ten+)
             (declare (type (integer 0 (#.+base58-ten+)) group))
             (setf num q)
             (loop for pos of-type fixnum from (1- stop) downto (- stop 10)
                   do (multiple-value-bind (rest digit) (floor group 58)
                        (setf group rest
                              (aref out pos)
                              (aref +base58-alphabet-bytes+ digit)))))))

(defun %put-base58 (num out end powers level)
  "Write NUM as base58 digits ending at END in OUT, +LEAF-DIGITS+ times
2^LEVEL of them, splitting at the POWERS below LEVEL."
  (declare (type (simple-array (unsigned-byte 8) (*)) out)
           (type (and fixnum unsigned-byte) end level)
           (type simple-vector powers))
  ;; The number is arbitrarily large.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((eql num 0))
    ((zerop level) (%put-leaf num out end +leaf-digits+))
    (t (let ((next (1- level)))
         (multiple-value-bind (high low) (floor num (svref powers next))
           (%put-base58 low out end powers next)
           (%put-base58 high out (- end (ash +leaf-digits+ next)) powers
                        next))))))

(defun %split-encode (input zeros)
  "What %GMP-ENCODE returns, worked out in Lisp."
  (declare (type (simple-array (unsigned-byte 8) (*)) input)
           (type (and fixnum unsigned-byte) zeros))
  ;; The size bound is a product of unknown size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         ;; log 256 / log 58 is below 1.366
         (bound (1+ (ceiling (* (- n zeros) 1366) 1000)))
         (powers (%split-powers bound))
         (level (length powers))
         (size (ash +leaf-digits+ level))
         (digits (make-array size :element-type '(unsigned-byte 8)
                                  :initial-element (char-code #\1))))
    (%put-base58 (%big-number input zeros n) digits size powers level)
    ;; The highest digits that are 0, written as `1', are not part of it.
    (let* ((start (or (position (char-code #\1) digits :test-not #'eql) size))
           (out (make-array (+ zeros (- size start))
                            :element-type '(unsigned-byte 8)
                            :initial-element (char-code #\1))))
      (replace out digits :start1 zeros :start2 start)
      out)))

(defun encode-base58 (input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  ;; The count of zero bytes is a boxed word to the vector functions.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (zeros (or (position-if-not #'zerop input) n)))
    (cond ((= zeros n)
           (make-array n :element-type '(unsigned-byte 8)
                         :initial-element (char-code #\1)))
          ((%gmp-p) (%gmp-encode input zeros))
          (t (%split-encode input zeros)))))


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
