;;; 3x3.lisp -- 3x3 timing of tac against GNU tac and fcoreutils tac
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
;;;   sbcl --script tac/tests/bench/3x3.lisp [OUTPUT-FILE]
;;;
;;; The program to time is bin/tac, or $TAC_BIN if that is set.  fcoreutils tac
;;; is ~/repos/fcoreutils/target/release/ftac, or $FTAC_BIN, and it is left out
;;; if that file is missing.  Build it in ~/repos/fcoreutils with
;;;
;;;   cargo build --release --locked --bin ftac

;;; Code:

(load (merge-pathnames "../../../tools/bench3x3.lisp" *load-truename*))

(defparameter *ftac*
  (probe-file (or (sb-ext:posix-getenv "FTAC_BIN")
                  (merge-pathnames "repos/fcoreutils/target/release/ftac"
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
 "tac"
 ;; label, whether the input is a pipe, options.  Each row runs every program
 ;; 27 times, so only two rows use a regexp, which GNU tac is slow with.
 '(("default, file"            nil "")
   ("default, pipe"            t   "")
   ("`-b`, file"               nil "-b")
   ("`-b`, pipe"               t   "-b")
   ("`-s ' '`, file"           nil "-s ' '")
   ("`-s ' '`, pipe"           t   "-s ' '")
   ("`-s line`, file"          nil "-s line")
   ("`-s line`, pipe"          t   "-s line")
   ("`-r -s ';'`, file"        nil "-r -s ';'")
   ("`-b -r -s '^a line'`, file" nil "-b -r -s '^a line'"))
 :program (or (sb-ext:posix-getenv "TAC_BIN")
              (merge-pathnames "../../../bin/tac"
                               (make-pathname :type nil
                                              :defaults *load-truename*)))
 :others (and *ftac* (list (list "ftac" *ftac*)))
 :lines *lines*
 :output (second sb-ext:*posix-argv*))

;;; 3x3.lisp ends here
