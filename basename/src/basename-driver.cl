;;; basename-driver.cl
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

;;; Output-level driver: writes basenames to a stream with terminator and
;;; optional shell quoting. Pure computation lives in api.cl.

;;; Code:

(in-package :basename.api)

(declaim (optimize (speed 3) (safety 1)))

(defun emit-basename (name suffix zero quote stream)
  "Write the basename of NAME and its terminator to STREAM.  Without QUOTE
   it writes straight from NAME's characters and allocates nothing."
  (let ((name (cstr name))
        (suffix (and suffix (cstr suffix))))
    (declare (type cstring name)
             (type (or null cstring) suffix))
    (multiple-value-bind (start end) (basename-range name suffix)
      (if quote
          (let ((slice (if (and (zerop start) (= end (length name)))
                           name
                           (subseq name start end))))
            (write-string (shell-quote slice) stream))
          (write-string name stream :start start :end end)))
    (write-char (if zero #\Nul #\Newline) stream)))

(defun output-basename (name &key suffix zero quote (stream *standard-output*))
  "Write the basename of NAME to STREAM with a terminator (NUL if ZERO,
   otherwise newline). If QUOTE, shell-quote the result. Returns the
   basename string (unquoted)."
  (let* ((result (basename name :suffix suffix))
         (output (if quote (shell-quote result) result)))
    (write-string output stream)
    (write-char (if zero #\Nul #\Newline) stream)
    result))

(defun basename-batch (names &key suffix zero quote (stream *standard-output*))
  "Process each name in NAMES, writing its basename to STREAM.
   SUFFIX (when non-nil) is removed from each name if present. ZERO selects
   NUL terminators instead of newlines. QUOTE enables shell quoting.
   Mirrors GNU basename's perform_basename loop."
  (dolist (name names)
    (emit-basename name suffix zero quote stream)))

;;; basename-driver.cl ends here
