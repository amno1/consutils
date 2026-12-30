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

(in-package #:printenv.driver)

(sb-alien:define-alien-variable ("environ" %environ)
                                sb-sys:system-area-pointer)

(defun %read-environ ()
  "Return C environ entries as raw byte-strings, or NIL when environ is NULL."
  (let ((env %environ))
    (unless (zerop (sb-sys:sap-int env))
      (loop for i from 0 by sb-vm:n-word-bytes
            for ptr = (sb-sys:sap-ref-sap env i)
            until (zerop (sb-sys:sap-int ptr))
            collect (sap-byte-string ptr)))))

(defun %flush-or-fail (out-fd)
  "Flush *OUT* to OUT-FD, reporting write errors and returning +EXIT-TROUBLE+."
  (let ((err (flush-output-buffer out-fd)))
    (when err
      (diag-errno err "write error")
      +exit-trouble+)))

(defun run (config &key (environment nil env-supplied-p) (out-fd 1))
  "Do what printenv does for CONFIG; returns the exit status."
  (let* ((raw-p (not env-supplied-p))
         (env (if env-supplied-p environment (%read-environ)))
         (byte-names-p (eq (name-external-format) :latin-1))
         (style (listing-quoting-style (printenv-config-quoting-style config)
                                       out-fd))
         (terminator (if (printenv-config-null-terminate config)
                         #.(char-code #\Nul)
                         #.(char-code #\Newline)))
         (variables (printenv-config-variables config))
         (*out* (make-array 4096 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0))
         (ok t))
    (flet ((entry-octets (s)
             (if raw-p (string-bytes s) (system-octets s)))
           (emit-octets (octets)
             (out-octets octets)
             (out-byte terminator)
             (when (>= (length *out*) 32768)
               (let ((fail (%flush-or-fail out-fd)))
                 (when fail
                   (return-from run fail))))))
      (if (null variables)
          (dolist (entry env)
            (let ((octets (entry-octets entry)))
              (emit-octets (if style
                               (string-bytes (format-entry octets style))
                               octets))))
          (dolist (name variables)
            (let* ((key (if (and raw-p (not byte-names-p))
                            (byte-string (system-octets name))
                            name))
                   (values (lookup-variable key env)))
              (dolist (v values)
                (let ((octets (entry-octets v)))
                  (emit-octets
                   (if style
                       (string-bytes (quote-string octets style
                                                   :escape-space nil))
                       octets))))
              (unless values
                (setf ok nil))))))
    (or (%flush-or-fail out-fd)
        (if ok 0 +exit-failure+))))

;;; driver.cl ends here
