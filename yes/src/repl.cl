;;; repl.cl -- yes as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:yes.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %yes-lines (line count stream)
  "Write LINE to STREAM COUNT times, or without end when COUNT is NIL."
  ;; Public Lisp API: the count and stream are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((filled (yes.api:build-filled-buffer line))
         (per-write (floor (length filled) (length line))))
    (if count
        (multiple-value-bind (writes rest) (floor (max 0 count) per-write)
          (dotimes (i writes)
            (write-string filled stream))
          (write-string filled stream :end (* rest (length line)))
          t)
        (loop (write-string filled stream)))))

(defun yes:yes (&key (operands '("y")) count (stream *standard-output*))
  "Output OPERANDS (default \"y\") repeatedly (COUNT times when COUNT is given,
otherwise indefinitely) to STREAM. Without COUNT, writing to standard output
ends only when it fails, and returns the errno."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless stream
    (return-from yes:yes nil))
  (let ((line (yes.api:build-yes-pattern
               (or (mapcar #'princ-to-string
                           (conslib.lisp:ensure-list operands))
                   '("y"))))
        (target (conslib.io:resolve-stream stream)))
    (if (and (null count)
             (typep target 'sb-sys:fd-stream)
             (eql (sb-sys:fd-stream-fd target) 1))
        (progn
          (finish-output target)
          (yes.api:write-forever
           (conslib.lisp:encode line (conslib.lisp:text-format line))))
        (%yes-lines line count stream))))

(defun yes:yes-string (count &key (operands '("y")))
  "Return COUNT lines of what YES writes for OPERANDS, as a string."
  (with-output-to-string (out)
    (yes:yes :operands operands :count count :stream out)))

;;; repl.cl ends here
