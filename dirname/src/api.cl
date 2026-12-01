;;; api.cl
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

;;; Pure dirname API:
;;; - LAST-COMPONENT-START — index where the final path component begins.
;;; - DIR-LEN              — length of the directory prefix of a path.
;;; - DIRNAME              — full POSIX operation, pure (no I/O).
;;;
;;; None of these append a terminator, quote output, or touch any stream;
;;; use OUTPUT-DIRNAME / DIRNAME-BATCH for I/O.

;;; Code:

(in-package :dirname.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Low-level helpers

(defun last-component-start (path)
  "Return the index within PATH where the final path component begins.
   Mirrors gnulib's `last_component (file) - file' on POSIX systems.

  (last-component-start \"foo\")      => 0
  (last-component-start \"a/b/c\")    => 4
  (last-component-start \"a/b/\")     => 2   ; trailing slash not a component
  (last-component-start \"/foo\")     => 1
  (last-component-start \"/\")        => 1   ; empty component after root
  (last-component-start \"//\")       => 2
  (last-component-start \"\")         => 0"
  (with-cstrings (path)
    (let* ((n (length path))
           (base 0))
      ;; Skip leading separators
      (loop while (and (< base n) (path-separator-p (char path base)))
            do (incf base))
      ;; Track the start of the run of non-separators that follows the
      ;; last separator encountered.
      (loop with last-was-slash
            for p of-type fixnum from base below n
            do (if (path-separator-p (char path p))
                   (setf last-was-slash t)
                   (when last-was-slash
                     (setf base p
                           last-was-slash nil))))
      base)))

(defun dir-len (path)
  "Return the length of the directory prefix of PATH, mirroring gnulib's
   `dir_len' on Linux (DOUBLE_SLASH_IS_DISTINCT_ROOT off, no drive letters).
   Returns 0 when PATH has no directory component.

  (dir-len \"/\")        => 1   ; root is its own directory
  (dir-len \"//\")       => 1
  (dir-len \"///\")      => 1
  (dir-len \"/foo\")     => 1
  (dir-len \"a/b\")      => 1
  (dir-len \"a//b\")     => 1
  (dir-len \"a/b/\")     => 1
  (dir-len \"foo\")      => 0
  (dir-len \"foo/\")     => 0
  (dir-len \"\")         => 0"
  (with-cstrings (path)
    (let* ((prefix-len (if (and (> (length path) 0)
                                (path-separator-p (char path 0)))
                           1
                           0))
           (length (last-component-start path)))
      ;; Strip trailing slashes from the prefix, but preserve the leading
      ;; root separator (prefix-len bytes).
      (loop while (and (< prefix-len length)
                       (path-separator-p (char path (1- length))))
            do (decf length))
      length)))


;;; Main API

(defun dirname (path)
  "Return the directory portion of PATH, or \".\" if PATH has no directory
   component. Pure function — no I/O, no quoting, no terminator.

   Mirrors GNU dirname's core logic on Linux:

  (dirname \"/usr/bin/sort\")   => \"/usr/bin\"
  (dirname \"/usr/bin/\")       => \"/usr\"
  (dirname \"dir1/str\")        => \"dir1\"
  (dirname \"stdio.h\")         => \".\"
  (dirname \"/\")               => \"/\"
  (dirname \"//\")              => \"/\"
  (dirname \"///usr/bin\")      => \"///usr\"
  (dirname \"\")                => \".\""
  (with-cstrings (path)
    (let ((len (dir-len path)))
      (if (zerop len)
          "."
          (subseq path 0 len)))))

;;; api.cl ends here
