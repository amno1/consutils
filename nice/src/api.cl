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

;;; Niceness parsing, get/adjust operations via nice(2), and execvp wrapper.

;;; Code:

(in-package :nice.api)

(declaim (optimize (speed 3) (safety 1)))

(defun parse-adjustment (str)
  "STR as a niceness adjustment clamped to [-39, 39], or NIL if it is not a
base 10 integer."
  (with-cstrings (str)
    (let* ((len (length str))
           (start (or (position-if-not #'c-isspace-p str) len))
           (signed (and (< start len) (find (char str start) "+-")))
           (digits (if signed (1+ start) start)))
      (when (and (< digits len)
                 (loop for j from digits below len
                       always (c-isdigit-p (char str j))))
        (let* ((n (parse-integer str :start digits))
               (magnitude (if (typep n '(integer 0 39)) n 39))
               (val (if (eql signed #\-) (- magnitude) magnitude)))
          (max +min-adjustment+ (min val +max-adjustment+)))))))

(declaim (ftype (function () (values (or null (signed-byte 32))
                                     (or null errno)))
                get-niceness)
         (ftype (function ((signed-byte 32)) (values (or null errno)))
                adjust-niceness))

(defun get-niceness ()
  "Return (values niceness nil) on success, or (values nil errno) on error."
  (clear-errno)
  (let ((n (%getpriority +prio-process+ 0))
        (err (errno)))
    (if (and (= n -1) (not (zerop err)))
        (values nil err)
        (values n nil))))

(defun adjust-niceness (inc)
  "Adjust process niceness by INC via getpriority/setpriority. Returns NIL or
errno."
  (multiple-value-bind (cur err) (get-niceness)
    (when err
      (return-from adjust-niceness err))
    (clear-errno)
    (if (= (%setpriority +prio-process+ 0 (+ cur inc)) -1)
        (errno)
        nil)))

(defun exec-command (argv-list)
  "Execute (first ARGV-LIST) via execvp with ARGV-LIST. Only returns on failure
(errno)."
  (with-c-argv (aptrs argv-list)
    (%execvp (first argv-list) aptrs)
    (errno)))

;;; api.cl ends here
