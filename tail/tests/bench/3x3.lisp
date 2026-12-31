;;; 3x3.lisp -- 3x3 timing of tail against GNU tail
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

;;; Run it with
;;;
;;;   sbcl --script tail/tests/bench/3x3.lisp [OUTPUT-FILE]
;;;
;;; The program to time is bin/tail, or $TAIL_BIN if that is set.  Following a
;;; file is not timed.

;;; Code:

(load (merge-pathnames "../../../tools/bench3x3.lisp" *load-truename*))

(bench3x3:run
 "tail"
 ;; label, whether the input is a pipe, options
 '(("10 lines, file"     nil "")
   ("10 lines, pipe"     t   "")
   ("`-n 1000000`, file" nil "-n 1000000")
   ("`-n 1000000`, pipe" t   "-n 1000000")
   ("`-n +10`, file"     nil "-n +10")
   ("`-n +10`, pipe"     t   "-n +10")
   ("`-c 50M`, file"     nil "-c 50M")
   ("`-c 50M`, pipe"     t   "-c 50M")
   ("`-c +10`, file"     nil "-c +10")
   ("`-c +10`, pipe"     t   "-c +10"))
 :program (or (sb-ext:posix-getenv "TAIL_BIN")
              (merge-pathnames "../../../bin/tail"
                               (make-pathname :type nil
                                              :defaults *load-truename*)))
 :output (second sb-ext:*posix-argv*))

;;; 3x3.lisp ends here
