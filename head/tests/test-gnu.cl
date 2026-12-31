;;; test-gnu.cl — Compare the head program (argument 1) with GNU head.
;;;
;;; For the same command line the output, the diagnostics, the exit status and
;;; what is left of standard input must be identical.

(load (merge-pathnames "../../../conslib/tests/gnu-run.cl"
                       *load-truename*))

(defpackage #:consutils.tests.head-gnu
  (:use #:cl #:conslib.gnu-test #:conslib.gnu-run))

(in-package #:consutils.tests.head-gnu)

(setf *program* "head"
      *gnu* "/usr/bin/head"
      *ours* (resolve-ours "head" "../../bin/head" *load-truename*
                           (first (cli-positional-args))))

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
  (sb-posix:mkdir (path "adir") #o755))

;;; The cases

(defun check-lines (name)
  "Check line counts on the file NAME."
  (loop for n in '("0" "1" "2" "5" "10" "1000"
                   "-0" "-1" "-2" "-5" "-1000" "-100000")
        ;; When head -n -N has nothing to print, GNU head leaves a file
        ;; partly read, so what is left is not compared there.
        for check = (if (and (char= (char n 0) #\-) (string/= n "-0"))
                        #'check-output
                        #'check-file)
        do (funcall check name "-n" n)
           (check-piped name "-n" n)
           (check-file name "---presume-input-pipe" "-n" n)))

(defun check-bytes (name)
  "Check byte counts on the file NAME."
  (loop for c in '("0" "1" "5" "4096" "65537" "1000000"
                   "-0" "-1" "-5" "-4096" "-65537" "-1000000")
        do (check-file name "-c" c)
           (check-piped name "-c" c)
           (check-file name "---presume-input-pipe" "-c" c)))

(defun check-zero (name)
  "Check counts of NUL-terminated lines on the file NAME."
  (loop for n in '("1" "3" "-1" "-3")
        do (check-output name "-z" "-n" n)
           (check-piped name "-z" "-n" n)))

(defun check-numbers ()
  "Check counts that leave something to print, from a file and a slow pipe."
  (loop for n in '("-1" "-5" "-5000")
        do (check-file "numbers" "-n" n))
  (loop for n in '("1" "5000" "-1" "-5000" "-90000")
        do (check-slow "numbers" "-n" n)
           (check-slow "numbers" "-c" n))
  ;; Only what head needs may be taken from the first part of a pipe.
  (check "head -c 3 leaves the rest of a pipe" '("-c" "3")
         :input '(:pipe "letters") :output "/dev/null" :rest t))

(defun check-sizes ()
  "Check the ways of writing a count."
  (loop for size in '("1b" "1kB" "1K" "1KiB" "1k" "1MB" "1M" "1m" "K" "b" "+3"
                      " 4" "0x10" "010" "1bB" "1B" "1Q"
                      "99999999999999999999" "-99999999999999999999"
                      "-1K" "-K" "" "x" "1x" "-x" "--1")
        do (check-args "-c" size "numbers")
           (check-args "-n" size "numbers"))
  (loop for old in '("-1" "-5" "-3c" "-2k" "-1b" "-1m" "-4l" "-5q" "-5v" "-3z"
                     "-2cq" "-1kl" "-0" "-1x" "-10f")
        do (check-args old "numbers")
           (check-args old "numbers" "one")))

(defparameter *command-lines*
  '(("one") ("one" "nonl" "empty") ("-q" "one" "nonl")
    ("--quiet" "--silent" "one" "nonl") ("-v" "one") ("-v" "empty" "empty")
    ("one" "nope" "nonl") ("nope" "one") ("adir" "one") ("-n" "1" "adir")
    ("-c" "-1" "adir") ("-v" "a b" "one") ("--lines=2" "numbers")
    ("--bytes=7" "numbers") ("--lin=2" "--verb" "numbers")
    ("--zero-terminated" "-n" "1" "nuls") ("numbers" "-n" "2")
    ("-n" "1" "-n" "3" "numbers") ("-c" "2" "-n" "2" "numbers")
    ("-n" "-2" "-n" "2" "numbers") ("--" "-n") ("-n") ("-c") ("--lines")
    ("-Z" "one") ("--nothing" "one") ("-n" "1" "-5" "one")
    ("-n" "2" "/proc/version") ("-c" "-3" "/proc/version")
    ("-n" "-1" "/proc/version")))

(defun check-operands ()
  "Check whole command lines, including several files and standard input."
  (loop for args in *command-lines*
        do (apply #'check-args args))
  (check-piped "numbers" "-")
  (check-piped "numbers" "-v")
  (check-piped "numbers" "-n" "2" "-" "one" "-")
  (check-piped "numbers" "-c" "3" "one" "-")
  (check-file "numbers" "-v")
  (check-file "numbers" "-n" "2" "-" "-"))

(defun check-failures ()
  "Check a full device and a closed standard input."
  ;; A short output fails when GNU head flushes it, with other words.
  (check "head -n 100000 numbers > /dev/full" '("-n" "100000" "numbers")
         :output "/dev/full")
  (check "head -c -1 numbers > /dev/full" '("-c" "-1" "numbers")
         :output "/dev/full")
  (check "head numbers <&-" '("numbers") :input '(:closed))
  (check "head - one <&-" '("-" "one") :input '(:closed))
  (check "head one - one <&-" '("one" "-" "one") :input '(:closed)))

(defun check-copies ()
  "Check that the count holds whichever way the copy is made."
  ;; The copy is spliced through a pipe when appending, goes into a pipe, or
  ;; uses sendfile into /dev/null.  What is left shows how much was taken.
  (loop for c in '("0" "1" "40000" "1048576" "3000001" "6000000")
        do (loop for output in '(:append :pipe "/dev/null")
                 do (check (format nil "head -c ~a < big > ~a" c output)
                           (list "-c" c)
                           :input '(:file "big") :output output :rest t))
           (check (format nil "cat big | head -c ~a | cat" c) (list "-c" c)
                  :input '(:pipe "big") :output :pipe :rest t)))

(defun run-checks ()
  "Write the input files and run every case."
  (make-files)
  (loop for name in *files*
        do (check-lines name)
           (check-bytes name)
           (check-zero name))
  (check-numbers)
  (check-sizes)
  (check-operands)
  (check-failures)
  (check-copies))

(setf *max-fail-prints* 8)

(with-temp-dir (dir "head-test-")
  (let ((*dir* dir))
    (run-checks)))

(report-and-exit)
