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
  (let* ((fields-p (eq (cut-config-mode config) :fields))
         (delim (or (cut-config-delim config) 9))
         (line-delim (if (cut-config-zero config) 0 10))
         (out-str (cut-config-out-delim config))
         (out-delim (cond (out-str
                           (if (zerop (length out-str))
                               (make-array 1 :element-type '(unsigned-byte 8)
                                             :initial-element 0)
                               (string-bytes out-str)))
                          (fields-p (make-array 1 :element-type '(unsigned-byte 8)
                                                  :initial-element delim))))
         (ranges (handler-case
                     (parse-range-list (cut-config-list config) fields-p)
                   (list-error (e)
                     (program-usage-failure "~a" (list-error-text e))))))
    (make-cut-plan
     :ranges (if (cut-config-complement config)
                 (complement-ranges ranges)
                 ranges)
     :fields-p fields-p
     :delim delim
     :out-delim out-delim
     :suppress (cut-config-suppress config)
     :line-delim line-delim
     :whitespace (cut-config-whitespace config)
     :merge (and fields-p
                 (null (cut-config-whitespace config))
                 (= (length out-delim) 1)
                 (= (aref out-delim 0) delim))
     :scanner (and (null (cut-config-whitespace config))
                   (or (not fields-p)
                       (/= delim line-delim))
                   (simd-available-p)))))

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
