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
  (dir-name path))

;;; api.cl ends here
