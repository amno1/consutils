;;; 3x3.lisp -- 3x3 timing of nl against GNU nl and fcoreutils nl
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
;;;   sbcl --script nl/tests/bench/3x3.lisp [OUTPUT-FILE]
;;;
;;; The program to time is bin/nl, or $NL_BIN if that is set.  fcoreutils nl
;;; is ~/repos/fcoreutils/target/release/fnl, or $FNL_BIN, and it is left out
;;; if that file is missing.  Build it in ~/repos/fcoreutils with
;;;
;;;   cargo build --release --locked --bin fnl

;;; Code:

(load (merge-pathnames "../../../tools/bench3x3.lisp" *load-truename*))

(defparameter *fnl*
  (probe-file (or (sb-ext:posix-getenv "FNL_BIN")
                  (merge-pathnames "repos/fcoreutils/target/release/fnl"
                                   (user-homedir-pathname)))))

;; A block of text that is repeated, with an empty line and a comment in it.
(defparameter *lines*
  "yes \"$(printf '%s\\n' \\
    'a line of ordinary text, about sixty bytes long' \\
    'another line, a little longer than the first one was' \\
    '' \\
    '; a comment that starts with a semicolon' \\
    'the last line of the block')\"")

(bench3x3:run
 "nl"
 ;; label, whether the input is a pipe, options
 '(("default, file"       nil "")
   ("default, pipe"       t   "")
   ("`-ba`, file"         nil "-ba")
   ("`-ba`, pipe"         t   "-ba")
   ("`-ba -n rz`, file"   nil "-ba -n rz")
   ("`-ba -n rz`, pipe"   t   "-ba -n rz")
   ("`-bp^;`, file"       nil "'-bp^;'")
   ("`-bp^;`, pipe"       t   "'-bp^;'")
   ("`-bn`, file"         nil "-bn")
   ("`-bn`, pipe"         t   "-bn"))
 :program (or (sb-ext:posix-getenv "NL_BIN")
              (merge-pathnames "../../../bin/nl"
                               (make-pathname :type nil
                                              :defaults *load-truename*)))
 :others (and *fnl* (list (list "fnl" *fnl*)))
 :lines *lines*
 :output (second sb-ext:*posix-argv*))

;;; 3x3.lisp ends here
