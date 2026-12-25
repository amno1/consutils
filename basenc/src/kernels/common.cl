;;; kernels/common.cl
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

;;; Constant tables shared by the base64 kernels: the 12-bit pair tables of
;;; the portable kernel and the vector constants of the AVX-512 kernel.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Portable kernel: 4096 entries, one per 12 bits of input.  Entry H holds the
;;; two output characters of H, the first one in the low byte, so that a
;;; little-endian 16-bit store writes them in the right order.

(deftype pair-table () '(simple-array (unsigned-byte 16) (4096)))

(defun make-pair-table (alphabet)
  (declare (type (simple-array (unsigned-byte 8) (64)) alphabet))
  (let ((table (make-array 4096 :element-type '(unsigned-byte 16))))
    (dotimes (h 4096 table)
      (setf (aref table h)
            (logior (aref alphabet (ash h -6))
                    (ash (aref alphabet (logand h 63)) 8))))))

(sb-ext:define-load-time-global +base64-pairs+
    (make-pair-table +base64-alphabet-bytes+))
(sb-ext:define-load-time-global +base64url-pairs+
    (make-pair-table +base64url-alphabet-bytes+))

;;; AVX-512 VBMI kernel (Muła & Lemire, "Base64 encoding and decoding at almost
;;; the speed of a memory copy", section on AVX-512 VBMI).
;;;
;;; 48 input bytes become 64 output characters in three instructions:
;;;
;;;  1. VPERMB turns every 3 input bytes b0 b1 b2 into the 4 bytes
;;;     b1 b0 b2 b1, so that each 6-bit group starts at a known bit offset
;;;     inside one 64-bit lane;
;;;  2. VPMULTISHIFTQB picks the eight 6-bit groups of each lane (the shifts
;;;     are 10 4 22 16 42 36 54 48), unaligned and in any order;
;;;  3. VPERMB with the groups as indices into the 64-byte alphabet.
;;;
;;; VPERMB looks only at the low 6 bits of an index, so the two stray top bits
;;; the multishift leaves in every byte do no harm.

#+avx512vbmi
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (defun bytes->u8.64 (bytes)
      (let ((v (make-array 64 :element-type '(unsigned-byte 8))))
        (dotimes (i 64) (setf (aref v i) (funcall bytes i)))
        (avx512bw:u8.64-aref v 0))))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:define-load-time-global +b64-shuffle+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 4)
                        (+ (* 3 g) (aref #(1 0 2 1) k)))))))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:define-load-time-global +b64-multishift+
      (bytes->u8.64 (lambda (i) (aref #(10 4 22 16 42 36 54 48) (mod i 8))))))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:define-load-time-global +b64-lookup+
      (bytes->u8.64 (lambda (i) (aref +base64-alphabet-bytes+ i)))))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:define-load-time-global +b64url-lookup+
      (bytes->u8.64 (lambda (i) (aref +base64url-alphabet-bytes+ i))))))

#+avx512vbmi
(declaim (inline low-bits-mask))

#+avx512vbmi
(defun low-bits-mask (k)
  "A mask with the K lowest of 64 bits set."
  (declare (type (integer 0 64) k)
           (optimize (speed 3) (safety 1))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (avx512bw:m8.64
   (if (= k 64)
       #xffffffffffffffff
       (the (unsigned-byte 64) (1- (the (unsigned-byte 64) (ash 1 k)))))))

#+avx512vbmi
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:define-load-time-global +u8-reverse-64+
    (bytes->u8.64 (lambda (i) (- 63 i)))))

;;; Steps that the decoders share.  They are macros, so that the vectors stay
;;; in registers across a decoder's loop.

#+avx512vbmi
(defmacro %take-block (mask out o bytes i i-step o-step)
  "Write BYTES through MASK to OUT at O, then step I and O past the block by
I-STEP and O-STEP."
  `(progn
     (setf (avx512bw:u8.64-sap-ref-masked ,mask ,out ,o) ,bytes)
     (incf ,i ,i-step)
     (incf ,o ,o-step)))

#+avx512vbmi
(defmacro %take-partial (i o decode)
  "Set I and O to the first two values of DECODE, and return from the enclosing
loop if the third one is false."
  `(multiple-value-bind (ni no more) ,decode
     (setf ,i ni ,o no)
     (unless more (return))))

#+avx512vbmi
(defmacro %after-clean-block (clean i o pairs)
  "Call PAIRS after the second clean block in a row and set I and O to its
values.  CLEAN is 1 if the last block was clean."
  `(if (= ,clean 1)
       (progn
         (setf ,clean 0)
         (multiple-value-setq (,i ,o) ,pairs))
       (setf ,clean 1)))

;;; Runtime ISA feature flags, refreshed on image startup via *INIT-HOOKS*.
(defun avx512-available-p ()
  "True if this build has the AVX-512 kernels and the CPU can run them."
  #+avx512vbmi (and (sb-simd-internals:avx512vbmi-supported-p) t)
  #-avx512vbmi nil)

(defun %best-implementation ()
  "The fastest implementation this processor can run."
  (if (avx512-available-p) :avx512 :generic))

(defun %detect-avx512dq-p ()
  #+avx512dq (and (sb-simd-internals:avx512dq-supported-p) t)
  #-avx512dq nil)

(defun %detect-avx512ifma-p ()
  #+avx512ifma (and (sb-simd-internals:avx512ifma-supported-p) t)
  #-avx512ifma nil)

(sb-ext:define-load-time-global +best-implementation+ (%best-implementation))
(sb-ext:define-load-time-global +has-avx512dq+ (%detect-avx512dq-p))
(sb-ext:define-load-time-global +has-avx512ifma+ (%detect-avx512ifma-p))

(defun %refresh-isa-features ()
  (setf +best-implementation+ (%best-implementation)
        +has-avx512dq+ (%detect-avx512dq-p)
        +has-avx512ifma+ (%detect-avx512ifma-p)))

(pushnew '%refresh-isa-features sb-ext:*init-hooks*)

(declaim (inline resolve-implementation))
(defun resolve-implementation (&optional (requested :auto))
  "REQUESTED is :GENERIC, :AVX512 or :AUTO (the fastest available).  Returns
the implementation to use, :GENERIC if :AVX512 is not available."
  (ecase requested
    (:generic :generic)
    ((:auto :avx512) +best-implementation+)))

;;; kernels/common.cl ends here
