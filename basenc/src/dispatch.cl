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

(defun avx512-available-p ()
  "True if this build has the AVX-512 kernels and the CPU can run them."
  #+avx512vbmi (and (sb-simd-internals:avx512vbmi-supported-p) t)
  #-avx512vbmi nil)

;;; CPUID is slow, call it only once: here for a loaded system, and again when a
;;; saved program starts, which may be on another processor.
(defun %best-implementation ()
  "The fastest implementation this processor can run."
  (if (avx512-available-p) :avx512 :generic))

(sb-ext:define-load-time-global +best-implementation+ (%best-implementation))

(defun %choose-implementation ()
  "Set +BEST-IMPLEMENTATION+ for the processor in use."
  (setf +best-implementation+ (%best-implementation)))

(pushnew '%choose-implementation sb-ext:*init-hooks*)

(declaim (inline resolve-implementation))
(defun resolve-implementation (&optional (requested :auto))
  "REQUESTED is :GENERIC, :AVX512 or :AUTO (the fastest available).  Returns
the implementation to use, :GENERIC if :AVX512 is not available."
  (ecase requested
    (:generic :generic)
    ((:auto :avx512) +best-implementation+)))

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

(defun wrap-lines-sap (src n dst width col &key (implementation :auto))
  "Copy N bytes from SRC to DST with a newline after every WIDTH bytes, COL
bytes of the first line being there already.  Returns the number of bytes
written and the new column."
  (declare (type sb-sys:system-area-pointer src dst)
           (type (and fixnum unsigned-byte) n col)
           (type (and fixnum (integer 1)) width))
  (kernel-call wrap-lines (resolve-implementation implementation) src n dst
               width col))

(defun encode-base64-lines-sap
    (src n dst scratch url width col &key (implementation :auto))
  "Encode the N bytes at SRC as base64 with a newline after every WIDTH > 0
characters of a line, COL characters being on the first line already.  Writes
to DST, which needs 4 * ceil(N / 3) + ceil((4 * ceil(N / 3) + COL) / WIDTH)
bytes.  SCRATCH takes the unwrapped text where the encoding and the wrapping
are not done in one go, and needs 4 * ceil(N / 3) bytes.  Returns the number of
bytes written and the new column."
  (declare (type sb-sys:system-area-pointer src dst scratch)
           (type (and fixnum unsigned-byte) n col)
           (type (and fixnum (integer 1)) width))
  ;; The buffers are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((impl (resolve-implementation implementation))
        (done 0)
        (o 0))
    (declare (type (and fixnum unsigned-byte) done o))
    #+avx512vbmi
    (when (and (eq impl :avx512) (>= width 64) (>= n 48))
      (setf done (* 48 (floor n 48)))
      (multiple-value-setq (o col)
        (encode-base64-lines-avx512-sap src done dst url width col)))
    (if (= done n)
        (values o col)
        (let ((m (kernel-call encode-base64 impl (sb-sys:sap+ src done)
                              (- n done) scratch url)))
          (declare (type (and fixnum unsigned-byte) m))
          (multiple-value-bind (o2 new-col)
              (kernel-call wrap-lines impl scratch m (sb-sys:sap+ dst o) width
                           col)
            (values (+ o (the (and fixnum unsigned-byte) o2)) new-col))))))

;;; dispatch.cl ends here
