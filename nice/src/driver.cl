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

(defun run (config)
  "Print current niceness or adjust niceness and exec COMMAND."
  (let ((cmd (nice-config-command config)))
    (when (null cmd)
      (multiple-value-bind (n err) (get-niceness)
        (when err
          (diag-errno err "cannot get niceness")
          (return-from run +exit-canceled+))
        (let ((werr (write-string-fd 1 (format nil "~d~%" n))))
          (when werr
            (diag-errno werr "write error")
            (return-from run +exit-canceled+)))
        (return-from run 0)))
    (let ((nerr (adjust-niceness (nice-config-adjustment config))))
      (when nerr
        (let ((werr (diag-errno nerr "cannot set niceness")))
          (when (or werr (not (or (= nerr sb-posix:eacces)
                                  (= nerr sb-posix:eperm))))
            (return-from run +exit-canceled+)))))
    (let ((err (exec-command cmd)))
      (diag-errno err "~a" (quote-arg (first cmd)))
      (if (= err sb-posix:enoent)
          +exit-enoent+
          +exit-cannot-invoke+))))

;;; driver.cl ends here
