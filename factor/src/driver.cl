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

;;; Driver for factor (CLI operands and delimiter-based stdin token reading).

;;; Code:

(in-package #:factor.driver)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +uuint-limit+ (ash 1 127))

(defun %process-token (token exponents-p debug-p)
  "Factor TOKEN and emit line; returns T on valid integer, NIL otherwise."
  ;; The number to factor is an arbitrary-precision integer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (token)
    (let ((n (parse-positive-integer token)))
      (unless n
        (lbuf-flush)
        (diag "~a is not a valid positive integer" (quote-arg token))
        (return-from %process-token nil))
      (when debug-p
        (write-string-fd 2 (if (< n +uuint-limit+)
                               "[using single-precision arithmetic] "
                               "[using arbitrary-precision arithmetic] ")))
      (lbuf-write-line (format-factors-line n (factorize n) exponents-p))
      t)))

(declaim (inline %delim-byte-p))
(defun %delim-byte-p (b)
  (declare (type (unsigned-byte 8) b))
  (or (= b 32) (= b 9) (= b 10)))

(defun %fill-stdin-buf (buf)
  "Read up to (length BUF) bytes from fd 0; return byte count, or NIL on EOF."
  ;; Stdin reading passes pinned byte buffer via raw pointer.
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:with-pinned-objects (buf)
    (loop with sap = (sb-sys:vector-sap buf)
          for r = (the fixnum (%read 0 sap (length buf)))
          do (cond
               ((> r 0) (return r))
               ((zerop r) (return nil))
               (t
                (let ((err (errno)))
                  (unless (= err sb-posix:eintr)
                    (lbuf-flush)
                    (diag-errno err "error reading input")
                    (maybe-exit +exit-failure+))))))))

(defun %tok-string (tok)
  "Convert byte vector TOK up to its first NUL byte into a byte-string,
clearing TOK."
  (declare (type (and (vector (unsigned-byte 8)) (not simple-array)) tok))
  ;; Underlying storage of adjustable byte vector.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((usable (or (position 0 tok) (length tok))))
    (prog1 (byte-string (the (simple-array (unsigned-byte 8) (*))
                             (sb-kernel:%array-data tok))
                        0 usable)
      (setf (fill-pointer tok) 0))))

(defun %do-stdin (exponents-p debug-p)
  "Read whitespace-delimited tokens (` ', `\\t', `\\n') from fd 0 and factor
each."
  (let ((ok t)
        (buf (make-array 8192 :element-type '(unsigned-byte 8)))
        (tok (make-array 64 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buf)
             (type (and (vector (unsigned-byte 8)) (not simple-array)) tok))
    (flet ((flush-tok ()
             (when (plusp (length tok))
               (unless (%process-token (%tok-string tok) exponents-p debug-p)
                 (setf ok nil)))))
      (loop for end = (%fill-stdin-buf buf)
            while end
            do (loop for i of-type fixnum from 0 below (the fixnum end)
                     for b of-type (unsigned-byte 8) = (aref buf i)
                     if (%delim-byte-p b)
                       do (flush-tok)
                     else
                       do (vector-push-extend b tok))
            finally (flush-tok)))
    ok))

(defun run (config)
  "Execute factor according to CONFIG; returns 0 if all inputs succeeded, 1
otherwise."
  (let ((*lbuf* (make-array (* 2 +factor-pipe-buf+)
                            :element-type '(unsigned-byte 8)))
        (*lbuf-len* 0)
        (*stdout-tty* (not (zerop (%isatty 1))))
        (exponents-p (factor-config-exponents-p config))
        (debug-p (factor-config-debug-p config))
        (operands (factor-config-operands config))
        (ok t))
    (if operands
        (dolist (op operands)
          (unless (%process-token op exponents-p debug-p)
            (setf ok nil)))
        (setf ok (%do-stdin exponents-p debug-p)))
    (lbuf-flush)
    (if ok 0 +exit-failure+)))

;;; driver.cl ends here
