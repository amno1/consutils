;;; test-gnu.cl — Compare the head program (argument 1) with GNU head.
;;;
;;; For the same command line the output, the diagnostics, the exit status and
;;; what is left of standard input must be identical.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.head-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.head-gnu)

(defparameter *gnu* "/usr/bin/head")

(defparameter *ours*
  (resolve-ours "head" "../../bin/head" *load-truename*
                (first (cli-positional-args))))

(defparameter *environment* (build-env))

(defvar *dir*)  ; the directory the test files are in

(defparameter *files*
  '("empty" "newline" "one" "nonl" "blanks" "onlynl" "nuls" "numbers"
    "longlines" "random"))

;;; Input files

(defun path (name)
  "Return the full name of the file NAME in the test directory."
  (path-join *dir* name))

(defun random-bytes (n)
  "Return N bytes read from /dev/urandom."
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((buffer (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence buffer in)
      buffer)))

(defun put (name data)
  "Write DATA, a string or a byte vector, into the test file NAME."
  (write-bytes-file (path name) data))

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
  (sb-posix:mkdir (path "adir") #o755))
