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

(declaim (ftype (function (double-float) (values (or null errno) &optional))
                xnanosleep)
         (ftype (function () (values &optional)) %pause-while-interrupted))

(defun %pause-while-interrupted ()
  "Wait for signals for as long as pause(2) is merely interrupted."
  (loop
    ;; pause(2) only ever returns by failing.
    (clear-errno)
    (%pause)
    (unless (= (errno) sb-posix:eintr)
      (return (values)))))

(defun xnanosleep (seconds)
  "Sleep for SECONDS, resuming across EINTR.
Returns NIL on success or errno on clock failure."
  ;; This is more than a timespec holds, so we pause.  If pause fails, we
  ;; sleep as long as we can, like gnulib.  FLOAT-NAN-P inspects the bits
  ;; without trapping.
  (when (and (not (sb-ext:float-nan-p seconds))
             (<= (float +time-t-max+ 0.0d0) seconds))
    (%pause-while-interrupted))
  (multiple-value-bind (sec nsec) (dtotimespec seconds)
    ;; 64-bit fields cover both LP64 and time64/x32 struct timespec.
    (sb-alien:with-alien ((ts (array (sb-alien:signed 64) 2)))
      (setf (sb-alien:deref ts 0) sec
            (sb-alien:deref ts 1) nsec)
      (loop with sap = (sb-alien:alien-sap ts)
            do (clear-errno)
               (when (zerop (%nanosleep sap sap))
                 (return nil))
               (let ((err (errno)))
                 (unless (= err sb-posix:eintr)
                   (return err)))))))

;;; api.cl ends here
