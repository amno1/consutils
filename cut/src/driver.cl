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

(in-package :cut)

(declaim (optimize (speed 3) (safety 1)))

(defun %config-plan (config)
  "Make a plan from CONFIG.  A bad LIST is a usage error."
  (let* ((utf8-p (utf8-locale-p))
         (mode (cut-config-mode config))
         (fields-p (eq mode :fields))
         (chars-p (and utf8-p (eq mode :chars)))
         (no-partial (and utf8-p (eq mode :bytes) (cut-config-no-partial config)))
         (delim-vec (cut-config-delim config))
         (delim-bytes (and delim-vec (> (length delim-vec) 1) delim-vec))
         (delim (cond (delim-bytes 0)
                      (delim-vec (aref delim-vec 0))
                      (t 9)))
         (line-delim (if (cut-config-zero config) 0 10))
         (out-str (cut-config-out-delim config))
         (out-delim (cond (out-str
                           (let ((b (%arg-bytes (cstr out-str))))
                             (if (zerop (length b))
                                 (make-array 1 :element-type '(unsigned-byte 8)
                                               :initial-element 0)
                                 b)))
                          (fields-p
                           (or delim-bytes
                               (make-array 1 :element-type '(unsigned-byte 8)
                                             :initial-element delim)))))
         (ranges (handler-case
                     (parse-range-list (cut-config-list config) fields-p)
                   (list-error (e)
                     (program-usage-failure "~a" (list-error-text e))))))
    (make-cut-plan
     :ranges (if (cut-config-complement config)
                 (complement-ranges ranges)
                 ranges)
     :fields-p fields-p
     :chars-p chars-p
     :no-partial no-partial
     :utf8 utf8-p
     :delim delim
     :delim-bytes delim-bytes
     :delim-simd-p (and delim-bytes (cons-re-simd-safe-p) t)
     :out-delim out-delim
     :suppress (cut-config-suppress config)
     :line-delim line-delim
     :whitespace (cut-config-whitespace config)
     :merge (and fields-p
                 (null (cut-config-whitespace config))
                 (if delim-bytes
                     (equalp out-delim delim-bytes)
                     (and (= (length out-delim) 1)
                          (= (aref out-delim 0) delim))))
     :scanner (and (null (cut-config-whitespace config))
                   (null delim-bytes)
                   (or (not fields-p)
                       (and (/= delim line-delim)
                            (or (not utf8-p) (< delim 128))))
                   (simd-tier)))))

(defun %open-input (name)
  "Open the input NAME and return its descriptor. If that fails, print a message
and return NIL. \"-\" is standard input."
  (declare (type cstring name))
  (if (string= name "-")
      0
      (handler-case (sb-posix:open name sb-posix:o-rdonly)
        (sb-posix:syscall-error (e)
          (diag "~a: ~a" (quote-name name)
                (strerror (sb-posix:syscall-errno e)))
          nil))))

(defun %cut-input (plan out name)
  "Cut the input NAME to OUT. Returns true if that worked without an error."
  (declare (type cstring name))
  (let ((fd (%open-input name)))
    (when fd
      (unwind-protect
           (let ((errno (cut-fd plan fd out)))
             (when errno
               (diag "~a: ~a" (quote-name name) (strerror errno)))
             (null errno))
        (unless (zerop fd)
          (sb-posix:close fd))))))

(defun run (config)
  "Cut the inputs in CONFIG to standard output. Returns the exit status."
  (let ((plan (%config-plan config)))
    (with-outbuf (out 1)
      (let* ((ok (loop with ok = t
                       for name of-type cstring
                         in (mapcar #'cstr (or (cut-config-files config)
                                               '("-")))
                       unless (%cut-input plan out name)
                         do (setf ok nil)
                       finally (return ok)))
             (errno (outbuf-flush out)))
        (when errno
          (diag "write error: ~a" (strerror errno)))
        (if (and ok (null errno)) 0 1)))))

;;; driver.cl ends here
