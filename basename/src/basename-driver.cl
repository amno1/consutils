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

(defun %format-basename (slice quote)
  "Apply QUOTE (NIL, T for shell-quote, or a quote-string keyword) to SLICE."
  (declare (type string slice))
  (cond ((or (null quote) (eq quote :literal)) slice)
        ((keywordp quote) (quote-string (system-octets slice) quote))
        (t (shell-quote slice))))

(defun %write-basename-entry (string start end zero quote stream)
  "Write STRING[START,END) to STREAM, quoted per QUOTE, then the terminator."
  (declare (type string string)
           (type fixnum start end))
  ;; String and stream types are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (or (null quote) (eq quote :literal))
      (write-string string stream :start start :end end)
      (let ((slice (if (and (zerop start) (= end (length string)))
                       string
                       (subseq string start end))))
        (write-string (%format-basename slice quote) stream)))
  (write-char (if zero #\Nul #\Newline) stream))

(defun emit-basename (name suffix zero quote stream)
  "Write the basename of NAME and its terminator to STREAM. Writes directly
from NAME's range without slice allocation when QUOTE is NIL."
  (declare (type string name)
           (type (or null string) suffix))
  (multiple-value-bind (start end) (basename-range name suffix)
    (%write-basename-entry name start end zero quote stream)))

(defun output-basename (name &key suffix zero quote (stream *standard-output*))
  "Write the basename of NAME to STREAM with a terminator (NUL if ZERO,
otherwise newline). QUOTE may be NIL, T (shell-quote), or a quoting style
keyword. Returns the unquoted basename string."
  (declare (type string name)
           (type (or null string) suffix))
  ;; Strings may be simple or non-simple.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((result (basename name :suffix suffix)))
    (declare (type string result))
    (%write-basename-entry result 0 (length result) zero quote stream)
    result))

(defun basename-batch (names &key suffix zero quote (stream *standard-output*))
  "Process each name in NAMES, writing its basename to STREAM.
SUFFIX (when non-nil) is removed from each name if present. ZERO selects NUL
terminators instead of newlines. QUOTE may be NIL, T, or a quoting style
keyword."
  (dolist (name names)
    (emit-basename name suffix zero quote stream)))

;;; basename-driver.cl ends here
