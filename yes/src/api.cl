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
  "Return PATTERN repeated as often as fits in TARGET-SIZE characters, but at
least once.  Mirrors yes.c's `bufused = bufalloc / copysize * copysize'."
  (declare (type (integer 1 #.most-positive-fixnum) target-size))
  ;; The size of the result is not typed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (pattern)
    (let* ((once (length pattern))
           (size (if (zerop once)
                     0
                     (* once (max 1 (floor target-size once)))))
           (out (make-string size)))
      (replace out pattern)
      ;; Copy what is there already, twice as much every time.
      (loop for done = once then (* 2 done)
            while (< 0 done size)
            do (replace out out :start1 done :end2 (min done (- size done))))
      out)))

;;; api.cl ends here
