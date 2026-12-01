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

;;; RUN returns the exit status.

;;; Code:

(in-package :echo)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config &key (out-fd 1))
  "Echo the words of CONFIG; returns the exit status (0, or 1 on a
write error)."
  (let* ((out (make-array 256 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0))
         (interpret (echo-config-interpret config))
         (stopped
           (loop for (word . more) on (echo-config-words config)
                 for octets = (system-octets word)
                 thereis (and interpret (interpret-escapes octets out))
                 unless interpret
                   do (loop for b across octets do (vector-push-extend b out))
                 when more
                   do (vector-push-extend #.(char-code #\Space) out))))
    (when (and (echo-config-display-return config) (not stopped))
      (vector-push-extend #.(char-code #\Newline) out))
    (let ((err (write-octets
                out-fd (coerce out '(simple-array (unsigned-byte 8) (*))))))
      (if err
          (progn (diag "write error: ~a" (strerror err)) 1)
          0))))

;;; driver.cl ends here
