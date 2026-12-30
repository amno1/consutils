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

(in-package #:echo.driver)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +out-limit+ 32768)

(defun %flush (out-fd)
  "Flush *OUT* to OUT-FD; return T on success or diagnose and return NIL."
  (declare (type (signed-byte 32) out-fd))
  (let ((err (flush-output-buffer out-fd)))
    (when err
      (diag-errno err "write error")
      (return-from %flush nil))
    t))

(defun run (config &key (out-fd 1))
  "Echo the words of CONFIG; returns the exit status (0, or 1 on a
write error)."
  (let* ((*out* (make-array (* 2 +out-limit+)
                            :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
         (interpret (echo-config-interpret config))
         (stopped
           (loop for (word . more) on (echo-config-words config)
                 for octets = (system-octets word)
                 thereis (and interpret (interpret-escapes octets *out*))
                 unless interpret
                   do (out-octets octets)
                 when more
                   do (out-byte #.(char-code #\Space))
                 when (>= (length *out*) +out-limit+)
                   do (unless (%flush out-fd)
                        (return-from run 1)))))
    (when (and (echo-config-display-return config) (not stopped))
      (out-byte #.(char-code #\Newline)))
    (if (%flush out-fd) 0 1)))

;;; driver.cl ends here
