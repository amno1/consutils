;;; decode.cl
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

;;; Streaming decoders, a port of the ones in GNU basenc (src/basenc.c and
;;; gnulib's base64.c and base32.c) so that they accept and reject the same
;;; input and write the same bytes before they fail.
;;;
;;; A decoder takes its input in slices, keeping what it needs between them
;;; in a DECODER, and is flushed at the end of the input:
;;;
;;;   (DECODE-SLICE decoder in n out)  =>  bytes written, true unless invalid
;;;   (DECODE-FINISH decoder out) => bytes written, true unless invalid, vector
;;;
;;; IN and OUT are raw memory; OUT needs room for N + 8 bytes, as no encoding
;;; decodes to more bytes than it has characters.  The decoded bytes of a slice
;;; that ends in an error are the ones before the first bad group, as GNU
;;; writes them: a group is 4 characters for base64, 8 for base32, 5 for z85, 2
;;; for base16, 8 for base2, and the bytes of a group that has started are
;;; written up to the byte that cannot be decoded.  Newlines are always skipped.
;;; The last byte of base58 is only known at the end, so DECODE-FINISH returns
;;; its bytes in the vector, the others in OUT.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Value tables: byte -> value of the digit, or -1.

(deftype s8-table () '(simple-array (signed-byte 8) (256)))

(declaim
 (ftype (function (string &optional (simple-array (signed-byte 8) (256)))
                  (values (simple-array (signed-byte 8) (256)) &optional))
        alphabet-values))
(defun alphabet-values
    (alphabet &optional (table (make-array 256 :element-type '(signed-byte 8)
                                           :initial-element -1)))
  (with-cstrings (alphabet)
    (loop for c across alphabet
          for i from 0
          do (setf (aref table (char-code c)) i))
    table))

(sb-ext:define-load-time-global +values-64+
    (alphabet-values +base64-alphabet+))
(sb-ext:define-load-time-global +values-64url+
    (alphabet-values +base64url-alphabet+))
(sb-ext:define-load-time-global +values-32+
    (alphabet-values +base32-alphabet+))
(sb-ext:define-load-time-global +values-z85+
                                (alphabet-values +z85-alphabet+))
(sb-ext:define-load-time-global +values-58+
    (alphabet-values +base58-alphabet+))

;;; GNU decodes base32hex by turning each 0-9A-V into the base32 character of
;;; the same value, and passing every other byte on unchanged to the base32
;;; decoder, so W-Z are accepted, with the values they have in base32.
(sb-ext:define-load-time-global +values-32hex+
  (let ((table (alphabet-values +base32-alphabet+)))
    (alphabet-values +base32hex-alphabet+ table)))

(sb-ext:define-load-time-global +values-16+
  (loop with table = (alphabet-values +base16-alphabet+)
        for c across "abcdef"
        for i from 10
        do (setf (aref table (char-code c)) i)
        finally (return table)))

;;; Bytes that --ignore-garbage keeps: 1 for the bytes of the alphabet (and `='
;;; where there is padding).
(defun %make-keep-table (encoding)
  (let ((keep
         (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
        (vals (ecase encoding
                  (:base64 +values-64+)
                  (:base64url +values-64url+)
                  (:base32 +values-32+)
                  (:base32hex (alphabet-values +base32hex-alphabet+))
                  (:base16 +values-16+)
                  (:base2msbf (alphabet-values +base2-alphabet+))
                  (:base2lsbf (alphabet-values +base2-alphabet+))
                  (:z85 +values-z85+)
                  (:base58 +values-58+))))
    (declare (type (simple-array (signed-byte 8) (256)) vals))
    (dotimes (c 256)
      (when (>= (aref vals c) 0) (setf (aref keep c) 1)))
    (when (encoding-has-padding-p encoding)
      (setf (aref keep 61) 1))
    ;; GNU tests z85 bytes with strchr, which finds the terminating NUL too.
    (when (eq encoding :z85)
      (setf (aref keep 0) 1))
    keep))

(sb-ext:define-load-time-global +keep-tables+
    (loop for encoding in +all-encodings+
          collect (cons encoding (%make-keep-table encoding))))

(defun keep-table (encoding)
  "The table of the bytes --ignore-garbage keeps for ENCODING; not to be
modified."
  (cdr (assoc encoding +keep-tables+)))

(defstruct (decoder (:constructor %make-decoder (kind values)))
  (kind nil :type symbol)
  (values nil :type s8-table)
  ;; Characters of the unfinished group (base64, base32, z85), or bits of the
  ;; unfinished byte (base2).
  (count 0 :type (integer 0 8))
  (buf (make-array 8 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (8)))
  ;; base16: the high nibble waiting for its low one, or -1.
  (nibble -1 :type (integer -1 15))
  ;; base2: the byte being put together.
  (octet 0 :type (unsigned-byte 8))
  ;; base58: the digits so far.
  (digits (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)))
  (ndigits 0 :type (and fixnum unsigned-byte)))

(defun make-decoder (encoding)
  (%make-decoder encoding
                 (ecase encoding
                   (:base64 +values-64+)
                   (:base64url +values-64url+)
                   (:base32 +values-32+)
                   (:base32hex +values-32hex+)
                   (:base16 +values-16+)
                   ((:base2msbf :base2lsbf) +values-64+)   ; unused
                   (:z85 +values-z85+)
                   (:base58 +values-58+))))

(defmacro u8 (sap i) `(sb-sys:sap-ref-8 ,sap ,i))


;;; base64: decode_4 of gnulib

(declaim (inline decode-group-64))
(defun decode-group-64 (vals buf inlen out o)
  "Decode the INLEN (2 to 4) characters in BUF as GNU decode_4 does.  Returns
the new offset into OUT, and false if the group is invalid; the bytes
decodable before the fault are written."
  (declare (type s8-table vals)
           (type (simple-array (unsigned-byte 8) (8)) buf)
           (type (integer 0 4) inlen)
           (type sb-sys:system-area-pointer out)
           (type (and fixnum unsigned-byte) o)
           (optimize (speed 3) (safety 1)))
  (let ((c0 (aref buf 0)) (c1 (aref buf 1)) (c2 (aref buf 2))
        (c3 (aref buf 3)))
    (let ((v0 (aref vals c0)) (v1 (aref vals c1)))
      (when (or (< inlen 2) (< v0 0) (< v1 0))
        (return-from decode-group-64 (values o nil)))
      (setf (u8 out o) (logand #xff (logior (ash v0 2) (ash v1 -4))))
      (incf o)
      (when (= inlen 2) (return-from decode-group-64 (values o nil)))
      (if (= c2 61)
          (when (or (/= inlen 4) (/= c3 61) (logtest v1 #x0f))
            (return-from decode-group-64 (values o nil)))
          (let ((v2 (aref vals c2)))
            (when (< v2 0) (return-from decode-group-64 (values o nil)))
            (setf (u8 out o) (logand #xff (logior (ash v1 4) (ash v2 -2))))
            (incf o)
            (when (= inlen 3) (return-from decode-group-64 (values o nil)))
            (if (= c3 61)
                (when (or (/= inlen 4) (logtest v2 #x03))
                  (return-from decode-group-64 (values o nil)))
                (let ((v3 (aref vals c3)))
                  (when (< v3 0) (return-from decode-group-64 (values o nil)))
                  (setf (u8 out o) (logand #xff (logior (ash v2 6) v3)))
                  (incf o)))))
      (values o t))))

(defvar *simd-decode* t
  "Set to NIL to decode with the portable code only, so that it can be tested
against the vector code.")

(declaim (inline %group-limit))
(defun %group-limit (simd i n)
  "Return how far to decode group by group from I in N bytes."
  (declare (type (and fixnum unsigned-byte) i)
           (type (and fixnum unsigned-byte) n))
  ;; With vector code we only decode a few, until it can take over again.
  (if simd (min n (+ i 64)) n))

(defmacro %decode-quads ((vals simd) in i n out o)
  "Decode groups of four Base64 characters from IN at I to OUT at O, up to the
first group with another byte in it.  N bytes are in IN.  With SIMD true only a
few groups are decoded."
  `(loop with limit of-type (and fixnum unsigned-byte)
           = (%group-limit ,simd ,i ,n)
         while (<= (+ ,i 4) limit)
         do (let ((v0 (aref ,vals (u8 ,in ,i)))
                  (v1 (aref ,vals (u8 ,in (+ ,i 1))))
                  (v2 (aref ,vals (u8 ,in (+ ,i 2))))
                  (v3 (aref ,vals (u8 ,in (+ ,i 3)))))
              (if (>= (logior v0 v1 v2 v3) 0)
                  (setf (u8 ,out ,o)
                        (logand #xff (logior (ash v0 2) (ash v1 -4)))
                        (u8 ,out (+ ,o 1))
                        (logand #xff (logior (ash v1 4) (ash v2 -2)))
                        (u8 ,out (+ ,o 2))
                        (logand #xff (logior (ash v2 6) v3))
                        ,i (+ ,i 4)
                        ,o (+ ,o 3))
                  (return)))))

(defun decode-slice-64 (dec in n out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((simd (and *simd-decode* (eq +best-implementation+ :avx512)))
        (vals (decoder-values dec))
        (buf (decoder-buf dec))
        (count (decoder-count dec))
        (i 0)
        (o 0))
    (declare (type (and fixnum unsigned-byte) i o)
             (type (integer 0 8) count))
    (loop
      (when (zerop count)
        ;; Long runs of whole groups and the line breaks between them, with
        ;; vector instructions.
        #+avx512vbmi
        (when (and simd (>= (- n i) 64))
          (multiple-value-setq (i o)
            (decode-base64-avx512-sap in i n out o
                                      (eq (decoder-kind dec) :base64url))))
        ;; Whole groups of alphabet characters are the common case.  We only
        ;; do a few at a time when the vector code can take over again.
        (%decode-quads (vals simd) in i n out o))
      (when (>= i n) (return))
      (let ((c (u8 in i)))
        (incf i)
        (unless (= c 10)
          (setf (aref buf count) c)
          (incf count)
          (when (= count 4)
            (multiple-value-bind (o2 ok) (decode-group-64 vals buf 4 out o)
              (setf o o2)
              (unless ok
                (setf (decoder-count dec) 0)
                (return-from decode-slice-64 (values o nil))))
            (setf count 0)))))
    (setf (decoder-count dec) count)
    (values o t)))

(defun decode-finish-64 (dec out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer out)
           (optimize (speed 3) (safety 1)))
  (let ((count (decoder-count dec))
        (buf (decoder-buf dec)))
    (if (zerop count)
        (values 0 t)
        (progn
          ;; Pad what is left, unless it ends in `=' already.
          (when (/= (aref buf (1- count)) 61)
            (loop for k from count below 4 do (setf (aref buf k) 61))
            (setf count 4))
          (decode-group-64 (decoder-values dec) buf count out 0)))))


;;; base32: decode_8 of gnulib

(defmacro %group-32-from-fifth ()
  "Decode the fifth to eighth characters of a group, in DECODE-GROUP-32.  It
uses the local macros C, V, FAIL, PUT and PADP which are defined there."
  `(progn
     (when (< (v 4) 0)
       (fail))
     (put (logior (ash (v 3) 4)
                  (ash (v 4) -1)))
     (cond
       ((padp 5)
        (when (or (not (padp 6))
                  (not (padp 7))
                  (logtest (v 4) #x01))
          (fail)))
       (t
        (when (or (< (v 5) 0)
                  (< (v 6) 0))
          (fail))
        (put (logior (ash (v 4) 7)
                     (ash (v 5) 2)
                     (ash (v 6) -3)))
        (cond
          ((not (padp 7))
           (when (< (v 7) 0)
             (fail))
           (put (logior (ash (v 6) 5) (v 7))))
          ((logtest (v 6) #x07) (fail)))))))

(declaim (inline decode-group-32))
(defun decode-group-32 (vals buf inlen out o)
  (declare (type s8-table vals)
           (type (simple-array (unsigned-byte 8) (8)) buf)
           (type (integer 0 8) inlen)
           (type sb-sys:system-area-pointer out)
           (type (and fixnum unsigned-byte) o)
           (optimize (speed 3) (safety 1)))
  (macrolet ((c (k) `(aref buf ,k))
             (v (k) `(aref vals (aref buf ,k)))
             (fail () `(return-from decode-group-32 (values o nil)))
             (put (form)
               `(progn (setf (u8 out o) (logand #xff ,form)) (incf o)))
             (padp (k) `(= (c ,k) 61)))
    (when (or (< inlen 8)
              (< (v 0) 0)
              (< (v 1) 0))
      (fail))
    (put (logior (ash (v 0) 3) (ash (v 1) -2)))
    (cond
      ((padp 2)
       (when (or (not (padp 3))
                 (not (padp 4))
                 (not (padp 5))
                 (not (padp 6))
                 (not (padp 7))
                 (logtest (v 1) #x03))
         (fail)))
      (t
       (when (or (< (v 2) 0)
                 (< (v 3) 0))
         (fail))
       (put (logior (ash (v 1) 6)
                    (ash (v 2) 1)
                    (ash (v 3) -4)))
       (cond
         ((padp 4)
          (when (or (not (padp 5))
                    (not (padp 6))
                    (not (padp 7))
                    (logtest (v 3) #x0f))
            (fail)))
         (t (%group-32-from-fifth)))))
    (values o t)))

(defmacro %decode-octets ((vals simd) in i n out o)
  "Decode groups of eight Base32 characters from IN at I to OUT at O, up to the
first group with another byte in it.  N bytes are in IN.  With SIMD true only a
few groups are decoded."
  `(loop with limit of-type (and fixnum unsigned-byte)
           = (%group-limit ,simd ,i ,n)
         while (<= (+ ,i 8) limit)
         do (let ((v0 (aref ,vals (u8 ,in ,i)))
                  (v1 (aref ,vals (u8 ,in (+ ,i 1))))
                  (v2 (aref ,vals (u8 ,in (+ ,i 2))))
                  (v3 (aref ,vals (u8 ,in (+ ,i 3))))
                  (v4 (aref ,vals (u8 ,in (+ ,i 4))))
                  (v5 (aref ,vals (u8 ,in (+ ,i 5))))
                  (v6 (aref ,vals (u8 ,in (+ ,i 6))))
                  (v7 (aref ,vals (u8 ,in (+ ,i 7)))))
              (if (>= (logior v0 v1 v2 v3 v4 v5 v6 v7) 0)
                  (setf (u8 ,out ,o)
                        (logand #xff (logior (ash v0 3) (ash v1 -2)))
                        (u8 ,out (+ ,o 1))
                        (logand #xff
                                (logior (ash v1 6) (ash v2 1) (ash v3 -4)))
                        (u8 ,out (+ ,o 2))
                        (logand #xff (logior (ash v3 4) (ash v4 -1)))
                        (u8 ,out (+ ,o 3))
                        (logand #xff
                                (logior (ash v4 7) (ash v5 2) (ash v6 -3)))
                        (u8 ,out (+ ,o 4))
                        (logand #xff (logior (ash v6 5) v7))
                        ,i (+ ,i 8)
                        ,o (+ ,o 5))
                  (return)))))

(defun decode-slice-32 (dec in n out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((simd (and *simd-decode* (eq +best-implementation+ :avx512)))
        (vals (decoder-values dec))
        (buf (decoder-buf dec))
        (count (decoder-count dec))
        (i 0)
        (o 0))
    (declare (type (and fixnum unsigned-byte) i o)
             (type (integer 0 8) count))
    (loop
      (when (zerop count)
        #+avx512vbmi
        (when (and simd (>= (- n i) 64))
          (multiple-value-setq (i o)
            (decode-base32-avx512-sap in i n out o
                                      (eq (decoder-kind dec) :base32hex))))
        (%decode-octets (vals simd) in i n out o))
      (when (>= i n) (return))
      (let ((c (u8 in i)))
        (incf i)
        (unless (= c 10)
          (setf (aref buf count) c)
          (incf count)
          (when (= count 8)
            (multiple-value-bind (o2 ok) (decode-group-32 vals buf 8 out o)
              (setf o o2)
              (unless ok
                (setf (decoder-count dec) 0)
                (return-from decode-slice-32 (values o nil))))
            (setf count 0)))))
    (setf (decoder-count dec) count)
    (values o t)))

(defun decode-finish-32 (dec out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer out)
           (optimize (speed 3) (safety 1)))
  (let ((count (decoder-count dec))
        (buf (decoder-buf dec)))
    (if (zerop count)
        (values 0 t)
        (progn
          (when (/= (aref buf (1- count)) 61)
            (loop for k from count below 8 do (setf (aref buf k) 61))
            (setf count 8))
          (decode-group-32 (decoder-values dec) buf count out 0)))))


;;; base16

(defun decode-slice-16 (dec in n out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((simd (and *simd-decode* (eq +best-implementation+ :avx512)))
        (vals (decoder-values dec))
        (nibble (decoder-nibble dec))
        (i 0)
        (o 0))
    (declare (type (and fixnum unsigned-byte) i o)
             (type (integer -1 15) nibble))
    (loop while (< i n)
          do (when (< nibble 0)
               #+avx512vbmi
               (when (and simd (>= (- n i) 64))
                 (multiple-value-setq (i o)
                   (decode-base16-avx512-sap in i n out o)))
               (loop with limit of-type (and fixnum unsigned-byte)
                 = (%group-limit simd i n)
                     while (<= (+ i 2) limit)
                     do (let ((v0 (aref vals (u8 in i)))
                              (v1 (aref vals (u8 in (+ i 1)))))
                          (if (>= (logior v0 v1) 0)
                              (setf (u8 out o) (logior (ash v0 4) v1)
                                    i (+ i 2)
                                    o (+ o 1))
                              (return)))))
             (when (< i n)
               (let ((c (u8 in i)))
                 (incf i)
                 (unless (= c 10)
                   (let ((v (aref vals c)))
                     (when (< v 0)
                       (setf (decoder-nibble dec) -1)
                       (return-from decode-slice-16 (values o nil)))
                     (if (< nibble 0)
                         (setf nibble v)
                         (progn (setf (u8 out o) (logior (ash nibble 4) v))
                                (incf o)
                                (setf nibble -1))))))))
    (setf (decoder-nibble dec) nibble)
    (values o t)))

(declaim (inline decode-finish-16))
(defun decode-finish-16 (dec out)
  (declare (ignore out))
  (values 0 (< (decoder-nibble dec) 0)))


;;; z85

(declaim (inline %put-z85-group))
(defun %put-z85-group (d0 d1 d2 d3 d4 out o)
  "Write the 4 bytes of the digits D0 to D4 to OUT at O.  Return false if they
stand for more than 32 bits, which GNU rejects."
  ;; Callers only pass digits from 0 to 84.  If we declared that, they would
  ;; be checked again here.
  (declare (type (signed-byte 8) d0 d1 d2 d3 d4)
           (type sb-sys:system-area-pointer out)
           (type (and fixnum unsigned-byte) o)
           (optimize (speed 3) (safety 1)))
  (let ((val (+ (* d0 85 85 85 85) (* d1 85 85 85) (* d2 85 85) (* d3 85) d4)))
    (declare (type fixnum val))
    (when (< val #x100000000)
      (setf (u8 out o) (ldb (byte 8 24) val)
            (u8 out (+ o 1)) (ldb (byte 8 16) val)
            (u8 out (+ o 2)) (ldb (byte 8 8) val)
            (u8 out (+ o 3)) (ldb (byte 8 0) val))
      t)))

(declaim (inline %z85-whole-groups))
(defun %z85-whole-groups (vals in i n out o)
  "Decode the groups of 5 digits at IN from I on, for as long as they are
complete and valid.  Returns the new I and O."
  (declare (type s8-table vals)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) i n o)
           (optimize (speed 3) (safety 1)))
  (loop while (<= (+ i 5) n)
        do (let ((d0 (aref vals (u8 in i)))
                 (d1 (aref vals (u8 in (+ i 1))))
                 (d2 (aref vals (u8 in (+ i 2))))
                 (d3 (aref vals (u8 in (+ i 3))))
                 (d4 (aref vals (u8 in (+ i 4)))))
             (unless (and (>= (logior d0 d1 d2 d3 d4) 0)
                          (%put-z85-group d0 d1 d2 d3 d4 out o))
               (return))
             (incf i 5)
             (incf o 4)))
  (values i o))

(defun decode-slice-z85 (dec in n out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((simd (and *simd-decode*
                   +has-avx512dq+
                   (eq +best-implementation+ :avx512)))
        (vals (decoder-values dec))
        (buf (decoder-buf dec))
        (count (decoder-count dec))
        (i 0)
        (o 0))
    (declare (type (and fixnum unsigned-byte) i o)
             (type (integer 0 8) count))
    (macrolet ((fail ()
                 `(progn (setf (decoder-count dec) 0)
                         (return-from decode-slice-z85 (values o nil)))))
      (loop
        (when (zerop count)
          #+(and avx512vbmi avx512dq)
          (when (and simd (>= (- n i) 64))
            (multiple-value-setq (i o) (decode-z85-avx512-sap in i n out o)))
          (multiple-value-setq (i o)
            (%z85-whole-groups vals in i (%group-limit simd i n) out o)))
        (when (>= i n) (return))
        (let ((c (u8 in i)))
          (incf i)
          (unless (= c 10)
            ;; The table is -1 for all that is not a Z85 digit.
            (let ((v (aref vals c)))
              (when (< v 0) (fail))
              (setf (aref buf count) v)
              (incf count)
              (when (= count 5)
                (unless (%put-z85-group (aref buf 0) (aref buf 1) (aref buf 2)
                                        (aref buf 3) (aref buf 4) out o)
                  (fail))
                (incf o 4)
                (setf count 0)))))))
    (setf (decoder-count dec) count)
    (values o t)))

(declaim (inline decode-finish-z85))
(defun decode-finish-z85 (dec out)
  (declare (ignore out))
  (values 0 (zerop (decoder-count dec))))


;;; base2

(declaim (inline %whole-octets))
(defun %whole-octets (in i n out o msb-first)
  "Decode the groups of 8 digits at IN from I on, a word at a time, for as long
as they contain only 0 and 1.  Returns the new I and O."
  (declare (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) i n o)
           (optimize (speed 3) (safety 1)))
  ;; Multiplying by this gathers the low bit of each byte into the top one.
  (loop with gather = (if msb-first #x8040201008040201 #x0102040810204080)
        while (<= (+ i 8) n)
        do (let ((w (sb-sys:sap-ref-64 in i)))
             (unless (= (logandc2 w #x0101010101010101) #x3030303030303030)
               (return))
             (setf (u8 out o)
                   (ldb (byte 8 56)
                        (ldb (byte 64 0)
                             (* (logand w #x0101010101010101) gather))))
             (incf i 8)
             (incf o)))
  (values i o))

(defun decode-slice-2 (dec in n out msb-first)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (let ((simd (and *simd-decode* (eq +best-implementation+ :avx512)))
        (octet (decoder-octet dec))
        (bits (decoder-count dec))
        (i 0)
        (o 0))
    (declare (type (and fixnum unsigned-byte) i o)
             (type (unsigned-byte 8) octet)
             (type (integer 0 8) bits))
    (loop
      (when (zerop bits)
        #+avx512vbmi
        (when (and simd (>= (- n i) 64))
          (multiple-value-setq (i o)
            (decode-base2-avx512-sap in i n out o msb-first)))
        (multiple-value-setq (i o)
          (%whole-octets in i (%group-limit simd i n) out o msb-first)))
      (when (>= i n) (return))
      (let ((c (u8 in i)))
        (incf i)
        (unless (= c 10)
          (unless (or (= c 48) (= c 49))
            (setf (decoder-octet dec) 0 (decoder-count dec) 0)
            (return-from decode-slice-2 (values o nil)))
          (setf octet (logior octet
                              (ash (- c 48) (if msb-first (- 7 bits) bits))))
          (incf bits)
          (when (= bits 8)
            (setf (u8 out o) octet)
            (incf o)
            (setf octet 0 bits 0)))))
    (setf (decoder-octet dec) octet (decoder-count dec) bits)
    (values o t)))

(declaim (inline decode-finish-2))
(defun decode-finish-2 (dec out)
  (declare (ignore out))
  (values 0 (zerop (decoder-count dec))))


;;; base58: GNU collects all digits and converts them at the end of the input.

(declaim (inline %b58-reserve))
(defun %b58-reserve (dec n)
  "Return the digit vector of DEC, grown first if N more digits would not fit."
  (declare (type decoder dec)
           (type (and fixnum unsigned-byte) n))
  (let ((digits (decoder-digits dec))
        (nd (decoder-ndigits dec)))
    (declare (type (and fixnum unsigned-byte) nd))
    (when (< (length digits) (+ nd n))
      (let ((new (make-array (max (* 2 (length digits)) (+ nd n))
                             :element-type '(unsigned-byte 8))))
        (replace new digits :end2 nd)
        (setf digits new (decoder-digits dec) new)))
    digits))

;; The macros below are parts of the loop of DECODE-SLICE-58.  They are macros
;; so that the vector constants stay in registers across the whole loop.

#+avx512vbmi
(defmacro %b58-bad-block ((in digits-sap i nd drop mask63) dv bad fail)
  "Handle a block of 64 bytes in which not all bytes are digits.
DV holds the values of the block and BAD has a bit for each byte which is not a
digit.  FAIL is evaluated if the byte at I is neither a digit nor a newline."
  `(let ((k (sb-kernel:count-trailing-zeros ,bad)))
     (declare (type (integer 0 63) k))
     (cond
       ;; The only such byte is a newline, so we remove it.
       ((and (= (u8 ,in (+ ,i k)) 10)
             (zerop (logand ,bad (1- ,bad))))
        (setf (avx512bw:u8.64-sap-ref-masked ,mask63 ,digits-sap ,nd)
              (avx512vbmi:u8.64-permute
               (avx512bw:u8.64-aref ,drop (* 64 k))
               ,dv))
        (incf ,i 64)
        (incf ,nd 63))
       ;; Take the digits before it, and skip it if it is a newline.
       (t
        (when (plusp k)
          (setf (avx512bw:u8.64-sap-ref-masked (low-bits-mask k)
                                               ,digits-sap ,nd)
                ,dv)
          (incf ,i k)
          (incf ,nd k))
        (if (= (u8 ,in ,i) 10)
            (incf ,i)
            ,fail)))))

#+avx512vbmi
(defmacro %b58-vector-digits ((digits in n i nd) fail)
  "Store in DIGITS from ND on the values of the Base58 digits of IN from I on,
64 bytes at a time, while that many of the N bytes are left.  Newlines are
dropped.  FAIL is evaluated at a byte which is neither."
  `(let ((lo +b58-decode-lo+)
         (hi +b58-decode-hi+)
         (drop +drop-byte-table+)
         (mask63 (low-bits-mask 63)))
     (declare (type avx512bw:u8.64 lo hi)
              (type (simple-array (unsigned-byte 8) (4096)) drop))
     (sb-sys:with-pinned-objects (,digits)
       (loop with digits-sap = (sb-sys:vector-sap ,digits)
             while (<= (+ ,i 64) ,n)
             do (let* ((v (avx512bw:u8.64-sap-ref ,in ,i))
                       (dv (avx512vbmi:u8.64-permi2 v lo hi))
                       (bad (avx512bw:m8.64-value
                             (avx512bw:m8.64-from-u8.64
                              (avx512bw:u8.64-or v dv)))))
                  (declare (type (unsigned-byte 64) bad))
                  (cond
                    ((zerop bad)
                     (setf (avx512bw:u8.64-sap-ref digits-sap ,nd) dv)
                     (incf ,i 64)
                     (incf ,nd 64))
                    (t (%b58-bad-block (,in digits-sap ,i ,nd drop mask63)
                                       dv bad ,fail))))))))

(defun decode-slice-58 (dec in n out)
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in)
           (type (and fixnum unsigned-byte) n)
           (ignore out)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((vals (decoder-values dec))
        (digits (%b58-reserve dec n))
        (nd (decoder-ndigits dec))
        (i 0))
    (declare (type (and fixnum unsigned-byte) nd i))
    #+avx512vbmi
    (when (and *simd-decode* (eq +best-implementation+ :avx512) (>= n 64))
      (%b58-vector-digits (digits in n i nd)
                          (progn
                            (setf (decoder-ndigits dec) nd)
                            (return-from decode-slice-58 (values 0 nil)))))
    (loop while (< i n)
          do (let ((c (u8 in i)))
               (incf i)
               (unless (= c 10)
                 (let ((v (aref vals c)))
                   (when (< v 0)
                     (setf (decoder-ndigits dec) nd)
                     (return-from decode-slice-58 (values 0 nil)))
                   (setf (aref digits nd) v)
                   (incf nd)))))
    (setf (decoder-ndigits dec) nd)
    (values 0 t)))

(defun decode-finish-58 (dec out)
  (declare (ignore out))
  ;; The count of digits is a boxed word to the vector functions.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((digits (decoder-digits dec))
         (nd (decoder-ndigits dec))
         (ones (or (position-if-not #'zerop digits :end nd) nd)))
    (values 0 t (if (= ones nd)
                    (make-array ones :element-type '(unsigned-byte 8)
                                     :initial-element 0)
                    (%mpn-decode-base58 digits ones nd)))))


;;; Dispatch

(defun decode-slice (dec in n out)
  "Decode the N bytes at IN into OUT, which needs N + 8 bytes.  Returns the
number of bytes written, and false if the input is invalid."
  (declare (type decoder dec)
           (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n))
  (ecase (decoder-kind dec)
    ((:base64 :base64url) (decode-slice-64 dec in n out))
    ((:base32 :base32hex) (decode-slice-32 dec in n out))
    (:base16 (decode-slice-16 dec in n out))
    (:z85 (decode-slice-z85 dec in n out))
    (:base2msbf (decode-slice-2 dec in n out t))
    (:base2lsbf (decode-slice-2 dec in n out nil))
    (:base58 (decode-slice-58 dec in n out))))

(defun decode-finish (dec out)
  "End of the input.  Returns the number of bytes written to OUT (8 bytes
are enough), whether the input was complete, and for base58 the decoded vector."
  (declare (type decoder dec) (type sb-sys:system-area-pointer out))
  (ecase (decoder-kind dec)
    ((:base64 :base64url) (decode-finish-64 dec out))
    ((:base32 :base32hex) (decode-finish-32 dec out))
    (:base16 (decode-finish-16 dec out))
    (:z85 (decode-finish-z85 dec out))
    ((:base2msbf :base2lsbf) (decode-finish-2 dec out))
    (:base58 (decode-finish-58 dec out))))

;;; decode.cl ends here
