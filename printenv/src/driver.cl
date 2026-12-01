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

;;; RUN returns the exit status: 0 if every variable asked for was found,
;;; 1 if not, 2 on a usage or output error.

;;; Code:

(in-package :printenv)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config &key (environment (sb-ext:posix-environ)) (out-fd 1))
  "Do what printenv does for CONFIG; returns the exit status."
  ;; The environment is a list of strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((style (printenv-config-quoting-style config))
         (style (if (and (null style) (= (%isatty out-fd) 1))
                    (%default-quoting-style)
                    style))
         (style (if (eq style :literal) nil style))
         (terminator (if (printenv-config-null-terminate config) 0 10))
         (variables (printenv-config-variables config))
         (out (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t
                          :fill-pointer 0))
         (ok t))
    (flet ((emit (string)
             (loop for b across (string-bytes string)
                   do (vector-push-extend b out))
             (vector-push-extend terminator out)))
      (if (null variables)
          (dolist (entry environment)
            (emit (format-entry (system-octets entry) style)))
          (let ((matches 0))
            (dolist (name variables)
              (let ((values (lookup-variable name environment)))
                (dolist (v values)
                  (emit (if style
                            (quote-string (system-octets v) style 0 nil
                                          :escape-space nil)
                            (byte-string (system-octets v)))))
                (when values (incf matches))))
            (setf ok (= matches (length variables))))))
    (let ((e (write-all out-fd
                        (coerce out '(simple-array (unsigned-byte 8) (*))))))
      (cond (e (diag "write error: ~a" (strerror e)) +exit-trouble+)
            (ok 0)
            (t +exit-failure+)))))

;;; driver.cl ends here
