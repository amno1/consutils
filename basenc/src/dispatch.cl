;;; dispatch.cl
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

;;; Choice between the portable and the SIMD kernels. The implementation is a
;;; keyword, :GENERIC or :AVX512, resolved once per run by
;;; RESOLVE-IMPLEMENTATION.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(defmacro kernel-call (base-name implementation &rest args)
  ;; Into :BASENC.API, not *PACKAGE*: callers of the inline functions are
  ;; elsewhere.
  (let ((avx512-fn (intern (concatenate 'string (symbol-name base-name)
                                        "-AVX512-SAP") :basenc.api))
        (generic-fn (intern (concatenate 'string (symbol-name base-name)
                                         "-GENERIC-SAP") :basenc.api)))
    `(ecase ,implementation
       (:generic (,generic-fn ,@args))
       (:avx512 ,(if (find :avx512vbmi *features*)
                     `(,avx512-fn ,@args)
                     `(,generic-fn ,@args))))))

(defun encode-base64-sap (src n dst &key url (implementation :auto))
  "Encode the N bytes at SRC as base64 (URL-safe if URL) into DST, which needs
4 * ceil(N / 3) bytes.  Returns the number of bytes written."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n))
  (kernel-call encode-base64 (resolve-implementation implementation) src n dst
               url))

(defun encode-base32-sap (src n dst &key hex (implementation :auto))
  "Encode the N bytes at SRC as base32 (base32hex if HEX) into DST, which needs
8 * ceil(N / 5) bytes.  Returns the number of bytes written."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n))
  (kernel-call encode-base32 (resolve-implementation implementation) src n dst
               hex))

(defun encode-base16-sap (src n dst &key (implementation :auto))
  "Encode the N bytes at SRC as uppercase hexadecimal into DST (2*N bytes)."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n))
  (kernel-call encode-base16 (resolve-implementation implementation) src n
               dst))

(defun encode-base2-sap (src n dst &key msb-first (implementation :auto))
  "Encode the N bytes at SRC as base2 ('0'/'1') into DST (8*N bytes)."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n))
  (kernel-call encode-base2 (resolve-implementation implementation) src n dst
               msb-first))

(defun encode-z85-sap (src n dst &key (implementation :auto))
  "Encode the N bytes at SRC (N multiple of 4) as Z85 into DST (5*(N/4) bytes)."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n))
  (let ((impl (resolve-implementation implementation)))
    #-(and avx512vbmi avx512dq) (declare (ignore impl))
    #+(and avx512vbmi avx512dq)
    (when (and (eq impl :avx512) +has-avx512dq+)
      (return-from encode-z85-sap (encode-z85-avx512-sap src n dst)))
    (encode-z85-generic-sap src n dst)))

(defun wrap-lines-sap (src n dst width col &key (implementation :auto))
  "Copy N bytes from SRC to DST with a newline after every WIDTH bytes, COL
bytes of the first line being there already.  Returns the number of bytes
written and the new column."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n col)
           (type (and fixnum (integer 1)) width))
  (kernel-call wrap-lines (resolve-implementation implementation) src n dst
               width col))

(defmacro %define-encode-lines-sap (name docstring base-name variant-arg step
                                    avx-lines-fn)
  #-avx512vbmi (declare (ignore step avx-lines-fn))
  `(defun ,name (src n dst scratch ,variant-arg width col
                 &key (implementation :auto))
     ,docstring
     (declare (type sb-sys:system-area-pointer src dst scratch)
              (type (and fixnum unsigned-byte) n col)
              (type (and fixnum (integer 1)) width)
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (let ((impl (resolve-implementation implementation))
           (done 0)
           (o 0))
       (declare (type (and fixnum unsigned-byte) done o))
       #+avx512vbmi
       (when (and (eq impl :avx512) (>= width 64) (>= n ,step))
         (setf done (* ,step (floor n ,step)))
         (multiple-value-setq (o col)
           (,avx-lines-fn src done dst ,variant-arg width col)))
       (if (= done n)
           (values o col)
           (let ((m (kernel-call ,base-name impl (sb-sys:sap+ src done)
                                 (- n done) scratch ,variant-arg)))
             (declare (type (and fixnum unsigned-byte) m))
             (multiple-value-bind (o2 new-col)
                 (kernel-call wrap-lines impl scratch m (sb-sys:sap+ dst o)
                              width col)
               (values (+ o (the (and fixnum unsigned-byte) o2)) new-col)))))))

(%define-encode-lines-sap encode-base64-lines-sap
  "Encode the N bytes at SRC as base64 with a newline after every WIDTH > 0
characters of a line, COL characters being on the first line already.  Writes
to DST, which needs 4 * ceil(N / 3) + ceil((4 * ceil(N / 3) + COL) / WIDTH)
bytes.  SCRATCH takes the unwrapped text where the encoding and the wrapping
are not done in one go, and needs 4 * ceil(N / 3) bytes.  Returns the number of
bytes written and the new column."
  encode-base64 url 48 encode-base64-lines-avx512-sap)

(%define-encode-lines-sap encode-base32-lines-sap
  "Encode the N bytes at SRC as base32 (base32hex if HEX) with a newline after
every WIDTH > 0 characters of a line, COL characters being on the first line
already.  SCRATCH needs 8 * ceil(N / 5) bytes for scalar/short-line tails.
Returns the number of bytes written and the new column."
  encode-base32 hex 40 encode-base32-lines-avx512-sap)

;;; dispatch.cl ends here
