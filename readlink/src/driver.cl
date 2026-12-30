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

(in-package #:readlink.driver)

(defun run (config &key (out-fd 1))
  "Execute readlink on CONFIG; returns the exit status (0 on success, 1 on
failure)."
  (let* ((zero (readlink-config-zero config))
         (style (and (not zero) (listing-quoting-style nil out-fd)))
         (delimiter (cond ((readlink-config-no-newline config) nil)
                          (zero #.(char-code #\Nul))
                          (t #.(char-code #\Newline))))
         (canonicalize (readlink-config-canonicalize config))
         (verbose (readlink-config-verbose config))
         (*out* (make-array 8192 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0))
         (status 0))
    (dolist (file (readlink-config-files config))
      (multiple-value-bind (val err)
          (if canonicalize
              (canonicalize-path file canonicalize)
              (read-symlink file))
        (cond
          (val
           (out-name val style)
           (when delimiter
             (out-byte delimiter))
           ;; Line by line, so that errors come in their place.
           (let ((werr (flush-output-buffer out-fd)))
             (when werr
               (diag-errno werr "write error")
               (return-from run +exit-failure+))))
          (t
           (setf status +exit-failure+)
           (when verbose
             (diag-errno err "~a" (quotef-arg file)))))))
    status))

;;; driver.cl ends here
