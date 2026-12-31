;;; test-gnu.cl -- compare the tac program (argument 1) with GNU tac
;;;
;;; Both programs get the same command line.  Output, error messages, exit
;;; status and the rest of standard input must be the same.
;;;
;;; Separators of several bytes on long inputs are compared with a simple
;;; reversal in Lisp, as GNU tac 9.12 gives other output when the separator is
;;; 4000 bytes long.

(load (merge-pathnames "../../../conslib/tests/gnu-run.cl"
                       *load-truename*))

(defpackage #:consutils.tests.tac-gnu
  (:use #:cl #:conslib.gnu-test #:conslib.gnu-run))

(in-package #:consutils.tests.tac-gnu)

(setf *program* "tac"
      *gnu* "/usr/bin/tac"
      *ours* (resolve-ours "tac" "../../bin/tac" *load-truename*
                           (first (cli-positional-args))))

;;; Input files

(defparameter *files*
  '("empty" "newline" "one" "nonl" "blanks" "onlynl" "nuls" "numbers"
    "longlines" "random" "colons" "unicode"))

;; Files that a regexp can be tried on.  GNU tac reads a file in pieces of
;; 8192 bytes, where ^ and $ then match too, so these are smaller than that.
(defparameter *small-files*
  '("empty" "newline" "one" "nonl" "blanks" "nuls" "colons" "unicode" "dots"))

(defun make-text ()
  "Write the files with separators of different kinds."
  (put "colons" "a:b::c:::d::::e::\"x::y\"")
  (put "unicode" (format nil "1é2ü3~%дж4д5~%é"))
  (put "dots" "1._2.__3.___4._a+b{2}ab12 34
xaaay+z")
  (put "sep-start" ":a:b:c"))

(defun make-files ()
  "Write the input files into the test directory."
  (put "empty" "")
  (put "newline" (bytes 10))
  (put "one" (bytes "one line" 10))
  (put "nonl" "no newline at end")
  (put "blanks" (bytes "a" 10 10 "b" 10 10 10 10 10 "c" 10 "d" 10 10 10))
  (put "onlynl" (make-string 30000 :initial-element #\Newline))
  (put "nuls" (bytes "a" 0 "bb" 10 0 10 "d" 0))
  (put "numbers"
       (format nil "~{~d~%~}" (loop for i from 1 to 100000 collect i)))
  (let ((long (make-string 700000 :initial-element #\x)))
    (put "longlines" (bytes long 10 "short" 10 long 10 "tail")))
  (put "random" (random-bytes 600000))
  (put "a b" (bytes "name with space" 10))
  (sb-posix:mkdir (path "adir") #o755)
  (make-text))

;;; The cases

(defparameter *option-sets*
  '(() ("-b") ("-s" ":") ("-b" "-s" ":") ("-s" "a") ("-s" "") ("-b" "-s" "")
    ("-s" "
") ("--before" "--separator=1")))

(defparameter *regex-sets*
  '("\\._+" "a+" "a\\+" "+b" "[0-9]+" "a.b" "1[^x]2" "a?b" "^" "$" "^$" "^a"
    "a$" "." "\\(a\\|b\\)c" "{2}" "a\\{2\\}" "[[:digit:]]" "\\n" "\\s" "\\w+"
    "\\<." "x*" "\\(.\\)\\1" ":+" "é\\|ü" "^;" "^\\(a\\|x\\)"
    "^x\\|y" "^." "^.*$" "^*"))

(defun check-options (name)
  "Check the option sets on the file NAME."
  (loop for options in *option-sets*
        do (apply #'check-args (append options (list name)))))

(defun check-regexps ()
  "Check the separators that are regular expressions."
  (dolist (name *small-files*)
    (dolist (pattern *regex-sets*)
      (check-args "-r" "-s" pattern name)
      (check-args "-b" "-r" "-s" pattern name))))

;;; Separators of several bytes
