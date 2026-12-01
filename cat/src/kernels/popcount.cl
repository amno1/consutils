;;; kernels/popcount.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; LOGCOUNT of a 64-bit word is a full call into a generic assembly
;;; routine in SBCL; there is no inline POPCNT.  The line-number counting
;;; kernels do two of them per 64 bytes, so give the compiler a VOP
;;; that is just the instruction (the same device wordcount uses).  POPCNT
;;; is on every x86-64 CPU since 2008.  Elsewhere POPCOUNT64 is LOGCOUNT.

;;; Code:

#+x86-64 (in-package "SB-C")

#+x86-64
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defknown cat.api::fpopcount ((unsigned-byte 64)) (integer 0 64)
      (flushable movable)
    :overwrite-fndb-silently t))

#+x86-64 (in-package "SB-VM")

#+x86-64
(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-vop (cat.api::fpopcount)
    (:policy :fast-safe)
    (:translate cat.api::fpopcount)
    (:args (x :scs (unsigned-reg)))
    (:arg-types unsigned-num)
    (:results (r :scs (unsigned-reg)))
    (:result-types unsigned-num)
    (:generator 1
      (inst popcnt r x))))

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

;; The out-of-line copy, for calls the compiler does not open-code.
#+x86-64
(defun fpopcount (x)
  "The number of one bits in X."
  ;; Under a debug policy the call below would not become the instruction,
  ;; and the function would call itself for ever.
  (declare (type (unsigned-byte 64) x)
           (optimize (speed 3) (safety 1) (debug 0)))
  (fpopcount x))

(declaim (inline popcount64))
(defun popcount64 (x)
  (declare (type (unsigned-byte 64) x))
  #+x86-64 (fpopcount x)
  #-x86-64 (logcount x))

;;; kernels/popcount.cl ends here
