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

;;; The cases

(defun check-counts (name flag counts)
  "Check the option FLAG with each of COUNTS on the file NAME."
  (loop for count in counts
        ;; GNU tail reads a pipe in pieces of its own size, so what is left of
        ;; a file read that way is only compared where it is read to the end.
        do (check-file name flag count)
           (check-piped name flag count)
           (check-file name "---presume-input-pipe" flag count)))

(defun check-file-counts (name)
  "Check line and byte counts on the file NAME."
  (check-counts name "-n" '("0" "1" "2" "5" "10" "1000" "100000" "+0" "+1"
                            "+2" "+5" "+1000" "+100000" "-1" "-5"))
  (check-counts name "-c" '("0" "1" "5" "4096" "65537" "1000000" "+0" "+1"
                            "+2" "+4097" "+65537" "+1000000" "-1" "-5"))
  (loop for count in '("1" "3" "+2" "+4")
        do (check-file name "-z" "-n" count)
           (check-piped name "-z" "-n" count)))

(defun check-slow-pipes ()
  "Check counts on an input that comes through a pipe in two parts."
  (loop for count in '("1" "5000" "+5000" "90000" "+90000")
        do (check-slow "numbers" "-n" count)
           (check-slow "numbers" "-c" count)))

(defun check-sizes ()
  "Check the ways of writing a count."
  (loop for size in '("1b" "1kB" "1K" "1KiB" "1k" "1MB" "1M" "1m" "K" "b" "+3"
                      "+1K" "-1K" " 4" "0x10" "010" "1bB" "1B" "1Q"
                      "99999999999999999999" "+99999999999999999999"
                      "9223372036854775807" "+9223372036854775807"
                      "--5" "---5" "+-3" "-+3" "-K" "" "+" "-" "x" "1x" "-x")
        do (check-args "-c" size "numbers")
           (check-args "-n" size "numbers")))

(defun check-old-forms ()
  "Check the old forms of the options."
  (loop for old in '("-1" "-5" "-3c" "-2b" "-1c" "-4l" "-c" "-l" "-b" "-10x"
                     "-5q" "+1" "+3" "+3c" "+2l" "+c" "+l" "+b" "+" "-0" "+0"
                     "-99999999999999999999")
        do (check-args old "numbers")
           (check-file "numbers" old)
           (check-args old "numbers" "one")
           (check-args old "--" "numbers")
           (check-args old "-n")))

(defparameter *command-lines*
  '(("one") ("one" "nonl" "empty") ("-q" "one" "nonl")
    ("--quiet" "--silent" "one" "nonl") ("-v" "one") ("-v" "empty" "empty")
    ("one" "nope" "nonl") ("nope" "one") ("adir" "one") ("-n" "1" "adir")
    ("-c" "1" "adir") ("-n" "+1" "adir") ("-c" "+1" "adir") ("-v" "adir")
    ("-v" "a b" "one") ("-v" "a:b") ("-v" "--" "-n") ("--lines=2" "numbers")
    ("--bytes=7" "numbers") ("--lin=2" "--verb" "numbers")
    ("--zero-terminated" "-n" "1" "nuls") ("numbers" "-n" "2")
    ("-n" "1" "-n" "3" "numbers") ("-c" "2" "-n" "2" "numbers")
    ("-n" "+2" "-n" "3" "numbers") ("-n" "0" "nope") ("-c" "0" "nope")
    ("-n" "+9223372036854775807" "nope") ("-n" "+0" "nope") ("-n") ("-c")
    ("--lines") ("-Z" "one") ("--nothing" "one") ("-n" "1" "-5" "one")
    ("-5" "-n" "2" "one") ("-q" "-5" "one")
    ("-n" "2" "/proc/version") ("-c" "3" "/proc/version")
    ("-n" "+1" "/proc/version") ("-c" "+3" "/proc/version")
    ("-n" "1" "/sys/kernel/mm/transparent_hugepage/enabled")
    ("-c" "3" "/sys/kernel/mm/transparent_hugepage/enabled")
    ("-c" "5" "/dev/zero") ("/dev/null") ("-c" "+1" "/dev/null")
    ("--retry" "one") ("--pid=1" "one") ("-s" "0.5" "one")
    ("--sleep-interval=inf" "one") ("-s" "-1" "one") ("-s" "x" "one")
    ("-s" "" "one") ("--pid=x" "one") ("--pid=-1" "one")
    ("--pid=99999999999" "one") ("--max-unchanged-stats=x" "one")
    ("--max-unchanged-stats=-1" "one") ("--max-unchanged-stats=0" "one")
    ("--follow=x" "one") ("--follow=" "one") ("-F" "-")
    ("--follow=name" "one" "-") ("--debug" "one")))

(defun check-operands ()
  "Check whole command lines, including several files and standard input."
  (loop for args in *command-lines*
        do (apply #'check-args args))
  (check-piped "numbers" "-")
  (check-piped "numbers" "-v")
  (check-piped "numbers" "-n" "2" "-" "one" "-")
  (check-piped "numbers" "-c" "3" "one" "-")
  (check-file "numbers" "-v")
  (check-file "numbers" "-n" "2" "-" "-")
  (check-file "numbers" "-n" "+39999" "-" "-")
  ;; Standard input that is a pipe is not followed.
  (check-piped "numbers" "-f")
  (check-piped "numbers" "-f" "-n" "2" "-"))

(defun check-failures ()
  "Check a full device and closed standard descriptors."
  ;; A short output fails when GNU tail flushes it, with other words.
  (check "tail -n 100000 numbers > /dev/full" '("-n" "100000" "numbers")
         :output "/dev/full")
  (check "tail -c 200000 numbers > /dev/full" '("-c" "200000" "numbers")
         :output "/dev/full")
  (check "tail -n +2 numbers > /dev/full" '("-n" "+2" "numbers")
         :output "/dev/full")
  (check "tail numbers <&-" '("numbers") :input '(:closed))
  (check "tail <&-" '() :input '(:closed))
  ;; If standard output is closed, the followed file must not get its
  ;; descriptor.
  (check "tail -f /dev/null >&-" '("-f" "/dev/null") :output :closed))

(defun check-copies ()
  "Check the output into a file that is appended to, a pipe and /dev/null."
  (loop for args in '(("-c" "0") ("-c" "40000") ("-c" "3000001")
                      ("-c" "6000000") ("-c" "+1") ("-c" "+1048576")
                      ("-n" "3000") ("-n" "+3000"))
        do (loop for output in '(:append :pipe "/dev/null")
                 do (check (format nil "tail ~{~a ~}< big > ~a" args output)
                           args
                           :input '(:file "big") :output output :rest t))
           (check (format nil "cat big | tail ~{~a ~}| cat" args) args
                  :input '(:pipe "big") :output :pipe :rest t)))

(defun appended-to-itself (program args)
  "Return what PROGRAM with ARGS makes of a file it appends to."
  (put "self" (format nil "~{~d~%~}" (loop for i from 1 to 500 collect i)))
  (sb-ext:run-program "/bin/sh"
                      (list* "-c" "exec timeout 5 \"$0\" \"$@\" self >> self"
                             program args)
                      :directory *dir* :error nil)
  (slurp "self"))

(defun check-self ()
  "Check a file that is its own output."
  (loop for args in '(("-n" "3") ("-c" "100") ("-n" "+10") ("-c" "+10"))
        do (check-eq (format nil "tail ~{~a ~}self >> self" args)
                     (appended-to-itself *gnu* args)
                     (appended-to-itself *ours* args))))

(defun run-checks ()
  "Write the input files and run every case."
  (make-files)
  (loop for name in *files*
        do (check-file-counts name))
  (check-slow-pipes)
  (check-sizes)
  (check-old-forms)
  (check-operands)
  (check-failures)
  (check-copies)
  (check-self))

(setf *max-fail-prints* 12)

(with-temp-dir (dir "tail-test-")
  (let ((*dir* dir))
    (run-checks)
    (check-following)))

(report-and-exit)
