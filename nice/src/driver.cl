;;; driver.cl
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

;;; Driver for nice.

;;; Code:

(in-package :nice)

(declaim (optimize (speed 3) (safety 1)))

(defun %print-niceness ()
  "Print the current niceness; return the exit status."
  ;; The values are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (n err) (get-niceness)
    (cond
      (err (diag-errno err "cannot get niceness") +exit-canceled+)
      (t (setf (fill-pointer *out*) 0)
         (out-octets (string-bytes (write-to-string n :base 10 :radix nil)))
         (out-byte 10)
         (let ((werr (flush-output-buffer)))
           (cond (werr (diag-errno werr "write error") +exit-canceled+)
                 (t 0)))))))

(defun %adjust (adjustment)
  "Change the niceness by ADJUSTMENT; return false if nice cannot go on."
  ;; The adjustment is an integer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (err reading-p) (adjust-niceness adjustment)
    (cond
      ((null err) t)
      (reading-p (diag-errno err "cannot get niceness") nil)
      ;; A process without the privilege runs the command all the same.
      (t (not (or (diag-errno err "cannot set niceness")
                  (not (or (= err sb-posix:eacces)
                           (= err sb-posix:eperm)))))))))

(defun run (config)
  "Print current niceness or adjust niceness and exec COMMAND."
  (let ((cmd (nice-config-command config)))
    (cond
      ((null cmd) (%print-niceness))
      ((not (%adjust (nice-config-adjustment config))) +exit-canceled+)
      (t (let ((err (exec-command cmd)))
           (diag-errno err "~a" (quote-arg (first cmd)))
           (if (= err sb-posix:enoent)
               +exit-enoent+
               +exit-cannot-invoke+))))))

;;; driver.cl ends here
