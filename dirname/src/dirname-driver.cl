;;; dirname-driver.cl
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

;;; Output-level driver: writes dirnames to a stream with terminator and
;;; optional shell quoting. Pure computation lives in api.cl.

;;; Code:

(in-package :dirname.api)

(declaim (optimize (speed 3) (safety 1)))

(defun output-dirname (name &key zero quote (stream *standard-output*))
  "Write the dirname of NAME to STREAM with a terminator (NUL if ZERO,
   otherwise newline). If QUOTE, shell-quote the result. Returns the
   dirname string (unquoted)."
  (let* ((result (dirname name))
         (output (if quote (shell-quote result) result)))
    (write-string output stream)
    (write-char (if zero #\Nul #\Newline) stream)
    result))

(defun dirname-batch (names &key zero quote (stream *standard-output*))
  "Process each name in NAMES, writing its dirname to STREAM.
   Mirrors GNU dirname's main output loop."
  (dolist (name names)
    (output-dirname name :zero zero :quote quote :stream stream)))

;;; dirname-driver.cl ends here
