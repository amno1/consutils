;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Driver logic for executing unlink on a target file, handling syscall errors
;;; and formatting diagnostics.

;;; Code:

(in-package :unlink.api)

(declaim (optimize (speed 3) (safety 1)))

(defun unlink-driver (file &key (error-stream *error-output*))
  "Attempt to unlink FILE. On failure, outputs diagnostic message to
   ERROR-STREAM and returns +UNLINK-FAILURE+. On success, returns
   +UNLINK-SUCCESS+."
  ;; ERROR-STREAM may be any output stream.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (progn
        (unlink-file file)
        +unlink-success+)
    (sb-posix:syscall-error (e)
      (format error-stream "~a: cannot unlink ~a: ~a~%"
              *program-name*
              (shell-quote file :always t)
              (strerror (sb-posix:syscall-errno e)))
      (finish-output error-stream)
      +unlink-failure+)))

;;; driver.cl ends here
