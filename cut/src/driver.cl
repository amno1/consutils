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

;;; Opening the inputs, and building the plan from the command line.

;;; Code:

(in-package #:cut.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %config-delim (config)
  "Return the field delimiter of CONFIG as two values: its bytes if it is more
than one byte long, else nil, and the byte itself, 0 in the former case."
  (let ((bytes (cut-config-delim config)))
    (cond ((null bytes) (values nil 9))
          ((> (length bytes) 1) (values bytes 0))
          (t (values nil (aref bytes 0))))))

(defun %config-out-delim (config fields-p delim-bytes delim)
  "Return the bytes to write between selected ranges, or nil for none."
  (let ((name (cut-config-out-delim config)))
    (cond (name
           (let ((bytes (%arg-bytes (cstr name))))
             (if (zerop (length bytes))
                 (make-array 1 :element-type '(unsigned-byte 8)
                               :initial-element 0)
                 bytes)))
          (fields-p
           (or delim-bytes
               (make-array 1 :element-type '(unsigned-byte 8)
                             :initial-element delim))))))

(defun %config-ranges (config fields-p out-delim)
  "Return the ranges that the LIST of CONFIG selects."
  (let ((ranges (handler-case
                    (parse-range-list (cut-config-list config) fields-p
                                      (null out-delim))
                  (list-error (e)
                    (program-usage-failure "~a" (list-error-text e))))))
    (if (cut-config-complement config)
        (complement-ranges ranges)
        ranges)))

(defun %config-merge-p (config delim-bytes delim out-delim)
  "True if the output delimiter of CONFIG equals its field delimiter."
  (declare (type (or null (simple-array (unsigned-byte 8) (*)))
                 delim-bytes out-delim)
           (type (unsigned-byte 8) delim))
  (and (null (cut-config-whitespace config))
       (if delim-bytes
           (equalp out-delim delim-bytes)
           (and (= (length out-delim) 1)
                (= (aref out-delim 0) delim)))))

(defun %config-scanner (config fields-p utf8-p delim)
  "Return the SIMD tier to scan with, or nil to cut line by line. DELIM is a
single byte."
  (declare (type (unsigned-byte 8) delim))
  (let ((line-delim (if (cut-config-zero config) 0 10)))
    (and (or (not fields-p)
             (cut-config-whitespace config)
             (and (/= delim line-delim)
                  (or (not utf8-p) (< delim 128))))
         (simd-tier))))

(defun %config-plan (config)
  "Make a plan from CONFIG.  A bad LIST is a usage error."
  (multiple-value-bind (delim-bytes delim) (%config-delim config)
    (let* ((utf8-p (utf8-locale-p))
           (mode (cut-config-mode config))
           (fields-p (eq mode :fields))
           (out-delim (%config-out-delim config fields-p delim-bytes delim)))
      (make-cut-plan
       :ranges (%config-ranges config fields-p out-delim)
       :fields-p fields-p
       :chars-p (and utf8-p (eq mode :chars))
       :no-partial (and utf8-p (eq mode :bytes) (cut-config-no-partial config))
       :utf8 utf8-p
       :delim delim
       :delim-bytes delim-bytes
       :out-delim out-delim
       :suppress (cut-config-suppress config)
       :line-delim (if (cut-config-zero config) 0 10)
       :whitespace (cut-config-whitespace config)
       :merge (and fields-p
                   (%config-merge-p config delim-bytes delim out-delim))
       :scanner (and (null delim-bytes)
                     (%config-scanner config fields-p utf8-p delim))))))

(defun %open-input (name out)
  "Open the input NAME and return its descriptor.  \"-\" is standard input.

If NAME cannot be opened, write what OUT holds, print a message and return NIL."
  (declare (type cstring name))
  (if (string= name "-")
      0
      (handler-case (sb-posix:open name sb-posix:o-rdonly)
        (sb-posix:syscall-error (e)
          ;; The output of the inputs before this one goes first, as in GNU.
          (outbuf-flush out)
          (diag "~a: ~a" (quote-name name)
                (strerror (sb-posix:syscall-errno e)))
          nil))))

(defun %cut-input (plan out name)
  "Cut the input NAME to OUT. Returns true if that worked without an error."
  (declare (type cstring name))
  (let ((fd (%open-input name out)))
    (when fd
      (unwind-protect
           (let ((errno (cut-fd plan fd out)))
             (when errno
               (outbuf-flush out)
               (diag "~a: ~a" (quote-name name) (strerror errno)))
             (null errno))
        ;; With standard input closed, a file can be opened as descriptor
        ;; 0, so the name tells whether it is standard input.
        (unless (string= name "-")
          (sb-posix:close fd))))))

(defun %stdin-close-failed-p (names)
  "Close standard input if it is one of NAMES.  Return true if that failed,
after printing a message."
  (declare (type list names))
  ;; The names are strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (member "-" names :test #'string=)
       (catch 'cut-exit
         (close-input-or-throw 'cut-exit)
         nil)))

(defun run (config &key close-stdin)
  "Cut the inputs in CONFIG to standard output. Returns the exit status.

CLOSE-STDIN is true to close standard input at the end, if it was used."
  (let ((plan (%config-plan config))
        (files (or (cut-config-files config) '("-"))))
    (with-outbuf (out 1)
      (let* ((ok (loop with ok = t
                       for name of-type cstring in (mapcar #'cstr files)
                       unless (%cut-input plan out name)
                         do (setf ok nil)
                       finally (return ok)))
             (errno (outbuf-flush out)))
        (when errno
          (diag "write error: ~a" (strerror errno)))
        (when (and close-stdin (%stdin-close-failed-p files))
          (setf ok nil))
        (if (and ok (null errno)) 0 1)))))

;;; driver.cl ends here
