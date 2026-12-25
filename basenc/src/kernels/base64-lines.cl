;;; kernels/base64-lines.cl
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

;;; Base64 and Base32 encoding with line wrapping in one pass (AVX-512 VBMI,
;;; lines of 64 characters or more).
;;;
;;; The 64 characters of an encoded block contain at most one line break when
;;; the lines are at least 64 characters long. If P characters still fit on the
;;; current line and P < 64, the block gets a newline after its first P
;;; characters. That is one VPERMI2B of the block and a vector of newlines with
;;; an index vector from a 64 row table (row P: take byte 0..P-1, then byte 0 of
;;; the second source, then bytes P..62), and the block's last character goes
;;; out by a masked store one byte further on. A block without a break is
;;; stored as it is. After simdutf's Icelake encoder, minus the VPEXPANDB.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

#+avx512vbmi
;; Row P: i -> i for i < P, a newline at P, i -> i - 1 after it.
(sb-ext:define-load-time-global +line-index-table+
  (let ((table (make-array (* 64 64) :element-type '(unsigned-byte 8))))
    (dotimes (p 64 table)
      (dotimes (i 64)
        (setf (aref table (+ (* p 64) i))
              (cond ((< i p) i)
                    ((= i p) 64)          ; first byte of the second source
                    (t (1- i))))))))

#+avx512vbmi
(defmacro %define-lines-64-encoder (name docstring (variant-arg)
                                    step shuffle-form multishift-form
                                         lookup-form
                                    encode-fn)
  (declare (type (integer 1 64) step))
  `(defun ,name (src n dst ,variant-arg width col)
     ,docstring
     (declare (type sb-sys:system-area-pointer src dst)
              (type (and fixnum unsigned-byte) n col)
              (type (and fixnum (integer 64)) width)
              (optimize (speed 3) (safety 1))
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (let ((shuffle ,shuffle-form)
           (multishift ,multishift-form)
           (lookup ,lookup-form)
           (newlines (avx512bw:u8.64 10))
           (table +line-index-table+)
           (last-byte (avx512bw:m8.64 (ash 1 63)))
           (tail-mask (low-bits-mask ,step))
           (i 0)
           (o 0)
           (room (- width col))
           (w64 (- width 64)))
       (declare (type (and fixnum unsigned-byte) room w64)
                (type avx512bw:u8.64 shuffle multishift lookup newlines)
                (type (simple-array (unsigned-byte 8) (4096)) table)
                (type (and fixnum unsigned-byte) i o))
       (macrolet ((emit (chars)
                    `(let ((chars ,chars))
                       (cond ((>= room 64)
                              ;; no break in this block
                              (setf (avx512bw:u8.64-sap-ref dst o) chars)
                              (incf o 64)
                              (decf room 64))
                             (t
                              (setf (avx512bw:u8.64-sap-ref dst o)
                                    (avx512vbmi:u8.64-permi2
                                     (avx512bw:u8.64-aref table (* 64 room))
                                     chars newlines))
                              ;; The 64th character, pushed one byte on.
                              (setf (avx512bw:u8.64-sap-ref-masked last-byte
                                                                   dst
                                                                   (+ o 1))
                                    chars)
                              (incf o 65)
                              (incf room w64)))))
                  (block-at (in)
                    `(emit (,',encode-fn (avx512bw:u8.64-sap-ref src (+ i ,in))
                                         shuffle multishift lookup))))
         (loop while (<= (+ i ,(+ (* 3 step) 64)) n)
               do (block-at 0)
                  (block-at ,step)
                  (block-at ,(* 2 step))
                  (block-at ,(* 3 step))
                  (incf i ,(* 4 step)))
         (loop while (<= (+ i 64) n)
               do (block-at 0)
                  (incf i ,step))
         ;; At most one block is left, and an unmasked load would read past N.
         (when (< i n)
           (emit (,encode-fn
                  (avx512bw:u8.64-sap-ref-masked-z tail-mask src i)
                  shuffle multishift lookup))))
       (values o (- width room)))))

#+avx512vbmi
(%define-lines-64-encoder encode-base64-lines-avx512-sap
  "Encode the N bytes at SRC, N a multiple of 48, with a newline after every
WIDTH >= 64 characters of a line, COL characters being on the first one already.
Returns the number of bytes written and the new column.  The newline after a
full line is only written when more text follows, as in WRAP-LINES-xxx-SAP."
  (url)
  48 +b64-shuffle+ +b64-multishift+ (if url +b64url-lookup+ +b64-lookup+)
  encode-vector)

#+avx512vbmi
(%define-lines-64-encoder encode-base32-lines-avx512-sap
  "Encode the N bytes at SRC, N a multiple of 40, as Base32/Base32hex with a
newline after every WIDTH >= 64 characters of a line, COL characters being on
the first one already.  Returns the number of bytes written and the new column."
  (hex)
  40 +b32-shuffle+ +b32-multishift+ (if hex +b32hex-lookup+ +b32-lookup+)
  encode-base32-vector)

;;; kernels/base64-lines.cl ends here
