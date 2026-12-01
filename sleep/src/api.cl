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
                xnanosleep)
         (ftype (function () (values &optional)) %pause-while-interrupted))

(defun %pause-while-interrupted ()
  "Wait for signals for as long as pause(2) is merely interrupted."
  (loop
    ;; pause(2) only ever returns by failing.
    (handler-case (sb-posix:pause)
      (sb-posix:syscall-error (e)
        (unless (= (the (signed-byte 32) (sb-posix:syscall-errno e))
                   sb-posix:eintr)
          (return (values)))))))

(defun xnanosleep (seconds)
  "Sleep for SECONDS, resuming across EINTR.
Returns NIL on success or errno on clock failure."
  ;; The SAP is boxed to pass it to the out-of-line binding.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-int:with-float-traps-masked (:overflow :underflow
                                   :invalid :divide-by-zero :inexact)
    ;; More than a timespec holds.  Should pause fail, sleep as long as one
    ;; can, as gnulib does.
    (when (<= (float +time-t-max+ 0.0d0) seconds)
      (%pause-while-interrupted)))
  (multiple-value-bind (sec nsec) (dtotimespec seconds)
    (sb-alien:with-alien ((ts (array sb-alien:long 2)))
      (setf (sb-alien:deref ts 0) sec
            (sb-alien:deref ts 1) nsec)
      (let ((sap (sb-alien:alien-sap ts)))
        (loop
          (clear-errno)
          (when (zerop (%nanosleep sap sap))
            (return nil))
          (let ((err (errno)))
            (unless (or (= err sb-posix:eintr) (zerop err))
              (return err))))))))

;;; api.cl ends here
