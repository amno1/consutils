;;; test-gnu.cl — Compare the tail program (argument 1) with GNU tail.
;;;
;;; For the same command line the output, the diagnostics, the exit status and
;;; what is left of standard input must be identical.  test-follow.cl does the
;;; same for tail -f, where files change while the programs run.

(load (merge-pathnames "../../../conslib/tests/gnu-run.cl" *load-truename*))

(defpackage #:consutils.tests.tail-gnu
  (:use #:cl #:conslib.gnu-test #:conslib.gnu-run))

(in-package #:consutils.tests.tail-gnu)

(setf *program* "tail"
      *gnu* "/usr/bin/tail"
      *ours* (resolve-ours "tail" "../../bin/tail" *load-truename*
                           (first (cli-positional-args))))

(load (merge-pathnames "test-follow.cl" *load-truename*))

(defparameter *files*
  '("empty" "newline" "one" "nonl" "blanks" "onlynl" "nuls" "numbers"
    "longlines" "random"))

;;; Input files

(defun make-files ()
  "Write the input files into the test directory."
  (put "empty" "")
  (put "newline" (bytes 10))
  (put "one" (bytes "one line" 10))
  (put "nonl" "no newline at end")
  (put "blanks" (bytes "a" 10 10 "b" 10 10 10 "c" 10 "d"))
  (put "onlynl" (make-string 3000 :initial-element #\Newline))
  (put "nuls" (bytes "a" 0 "bb" 0 0 "ccc" 0 "d"))
  (put "numbers"
       (format nil "~{~d~%~}" (loop for i from 1 to 40000 collect i)))
  (let ((long (make-string 200000 :initial-element #\x)))
    (put "longlines" (bytes long 10 "short" 10 long 10 "tail")))
  (put "random" (random-bytes 300000))
  (put "big" (random-bytes 5000000))
  (put "letters" "abcdefgh")
  (put "a b" (bytes "name with space" 10))
  (put "a:b" (bytes "name with colon" 10))
  (put "-n" (bytes "dash name" 10))
  (sb-posix:mkdir (path "adir") #o755))

