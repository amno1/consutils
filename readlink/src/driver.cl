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

;;; Execution driver for readlink: performs symlink reading or canonicalization,
;;; quoting, diagnostic formatting, and exit status reporting.

;;; Code:

(in-package :readlink)

(declaim (optimize (speed 3) (safety 1)))

(defun %output-octets (name style)
  "Return the bytes that print NAME, quoted in STYLE if there is one."
  (if style
      (string-bytes (quote-string (system-octets name) style 0 nil
                                  :escape-space nil))
      (system-octets name)))

(defun run (config &key (out-fd 1))
  "Execute readlink on CONFIG; returns the exit status (0 on success, 1 on
failure)."
  (let* ((zero (readlink-config-zero config))
         (quote-output (and (not zero)
                            (= (%isatty out-fd) 1)
                            (let ((style (%default-quoting-style)))
                              (if (eq style :literal) nil style))))
         (no-newline (readlink-config-no-newline config))
         (delimiter (cond (no-newline nil)
                          (zero 0)
                          (t 10)))
         (canonicalize (readlink-config-canonicalize config))
         (verbose (readlink-config-verbose config))
         (status 0))
    (dolist (file (readlink-config-files config))
      (multiple-value-bind (val err)
          (if canonicalize
              (canonicalize-path file canonicalize)
              (read-symlink file))
        (cond
          (val
           (let* ((octets (%output-octets val quote-output))
                  (werr (write-all out-fd octets)))
             (when werr
               (diag "write error: ~a" (strerror werr))
               (return-from run 1))
             (when delimiter
               (let ((derr (write-all out-fd (make-array
                                              1 :element-type '(unsigned-byte 8)
                                              :initial-contents (list
                                                                 delimiter)))))
                 (when derr
                   (diag "write error: ~a" (strerror derr))
                   (return-from run 1))))))
          (t
           (setf status 1)
           (when verbose
             (diag "~a: ~a" (quotef-arg file) (strerror err)))))))
    status))

;;; driver.cl ends here
