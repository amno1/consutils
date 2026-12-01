;;; api.cl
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

;;; xnanosleep.

;;; Code:

(in-package :sleep.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (ftype (function (double-float) (values (or null errno) &optional))
                xnanosleep))

(defun xnanosleep (seconds)
  "Sleep for SECONDS (double-float >= 0), resuming across EINTR.
Returns NIL on success or errno on clock failure."
  (sb-int:with-float-traps-masked (:overflow :underflow
                                   :invalid :divide-by-zero :inexact)
    (when (<= 9223372036854775808.0d0 seconds)
      (loop
        ;; pause(2) only ever returns by failing.
        (handler-case (sb-posix:pause)
          (sb-posix:syscall-error (e)
            (unless (= (the (signed-byte 32) (sb-posix:syscall-errno e))
                       sb-posix:eintr)
              (return))))))
    (let* ((clamped (min seconds (float +time-t-max+ 0.0d0)))
           (sec (truncate (the (double-float 0d0 9.3d18) clamped)))
           (frac (- clamped (float sec 0.0d0)))
           (ns (max 0 (ceiling (the (double-float -1d0 1d10)
                                    (* frac 1000000000.0d0))))))
      (declare (type (double-float 0d0 9.3d18) clamped)
               (type (signed-byte 64) sec)
               (type (integer 0 1000000001) ns))
      (when (>= ns 1000000000)
        (setf ns 0)
        (if (< sec +time-t-max+)
            (incf sec)
            (setf ns 999999999)))
      (let ((ts (make-array 16 :element-type '(unsigned-byte 8)
                               :initial-element 0)))
        (sb-sys:with-pinned-objects (ts)
          (let ((sap (sb-sys:vector-sap ts)))
            (setf (sb-sys:signed-sap-ref-64 sap 0) sec
                  (sb-sys:signed-sap-ref-64 sap 8) ns)
            (loop
              (clear-errno)
              (when (zerop (%nanosleep sap sap))
                (return-from xnanosleep nil))
              (let ((err (errno)))
                (unless (or (= err sb-posix:eintr) (zerop err))
                  (return-from xnanosleep err))))))))))

;;; api.cl ends here
