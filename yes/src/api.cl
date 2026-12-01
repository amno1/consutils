;;; api.cl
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

;;; Pure pattern builders. No I/O; library users can build a pattern with
;;; BUILD-YES-PATTERN and format it however they like, or expand it with
;;; BUILD-FILLED-BUFFER for their own write loop.

;;; Code:

(in-package :yes.api)

(declaim (optimize (speed 3) (safety 1)))

(defun build-yes-pattern (operands)
  "Build the output line from OPERANDS: space-joined, terminated with
   a newline. OPERANDS is a non-empty list of strings.

  (build-yes-pattern '(\"y\"))          => \"y\\n\"
  (build-yes-pattern '(\"foo\" \"bar\")) => \"foo bar\\n\"
  (build-yes-pattern '(\"\"))            => \"\\n\""
  (with-output-to-string (out)
    (format out "~{~a~^ ~}" operands)
    (write-char #\Newline out)))

(defun build-filled-buffer (pattern &key (target-size 8192))
  (declare (type (integer 1 #.most-positive-fixnum) target-size))
  "Return a string at least ~TARGET-SIZE characters long, formed by
   repeating PATTERN. Mirrors yes.c's `bufused = bufalloc / copysize *
   copysize': the result is the largest multiple of (length PATTERN)
   that does not exceed TARGET-SIZE (but at least one copy)."
  (with-cstrings (pattern)
    (let* ((pat-len (max 1 (length pattern)))
           (reps (max 1 (floor target-size pat-len))))
      (with-output-to-string (out)
        (loop repeat reps
              do (write-string pattern out))))))

;;; api.cl ends here
