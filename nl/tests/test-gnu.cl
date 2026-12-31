;;; test-gnu.cl -- compare the nl program (argument 1) with GNU nl
;;;
;;; Both programs get the same command line.  Output, error messages, exit
;;; status and the rest of standard input must be the same.

(load (merge-pathnames "../../../conslib/tests/gnu-run.cl"
                       *load-truename*))

(defpackage #:consutils.tests.nl-gnu
  (:use #:cl #:conslib.gnu-test #:conslib.gnu-run))

(in-package #:consutils.tests.nl-gnu)

(setf *program* "nl"
      *gnu* "/usr/bin/nl"
      *ours* (resolve-ours "nl" "../../bin/nl" *load-truename*
                           (first (cli-positional-args))))

(defparameter *files*
  '("empty" "newline" "one" "nonl" "blanks" "onlynl" "nuls" "numbers"
    "longlines" "random" "pages"
    "open-a" "open-b" "open-c"))

;;; Input files

(defun make-pages ()
  "Write the files with section delimiters."
  (put "pages" (format nil "~{~a~%~}"
                       '("\\:\\:\\:" "head" "" "\\:\\:" "body one" ""
                         "body two"
                         "\\:" "foot" "\\:\\:\\:\\:" "\\:\\" ":\\" "\\:x"
                         "\\:\\:" "" "" "" "x" "" "" "\\:\\:\\:" "" "h2")))
  (put "open-a" (format nil "a~%\\:~%"))
  (put "open-b" (format nil "b~%\\:\\:\\:~%"))
  (put "open-c" (format nil "\\:\\:~%d"))
  (put "one-char" (format nil "a~%x:x:x:~%b~%x:x:~%c~%x:~%d~%"))
  (put "word" (format nil "a~%foofoofoo~%b~%foofoo~%c~%foo~%d~%"))
  (put "wide" (format nil "a~%é:é:é:~%b~%é:é:~%c~%é:~%d~%")))

(defun make-files ()
  "Write the input files into the test directory."
  (put "empty" "")
  (put "newline" (bytes 10))
  (put "one" (bytes "one line" 10))
  (put "nonl" "no newline at end")
  (put "blanks" (bytes "a" 10 10 "b" 10 10 10 10 10 "c" 10 "d" 10 10 10))
  (put "onlynl" (make-string 3000 :initial-element #\Newline))
  (put "nuls" (bytes "a" 0 "bb" 10 0 10 "d"))
  (put "numbers"
       (format nil "~{~d~%~}" (loop for i from 1 to 100000 collect i)))
  (let ((long (make-string 700000 :initial-element #\x)))
    (put "longlines" (bytes long 10 "short" 10 long 10 "tail")))
  (put "random" (random-bytes 600000))
  (put "a b" (bytes "name with space" 10))
  (sb-posix:mkdir (path "adir") #o755)
  (make-pages))

;;; The cases

(defparameter *option-sets*
  '(() ("-ba") ("-bt") ("-bn") ("-ba" "-l2") ("-ba" "-l3")
    ("-ha" "-fa") ("-ha" "-ba" "-fa" "-p") ("-ht" "-ft") ("-p")
    ("-n" "ln") ("-n" "rn") ("-n" "rz") ("-w" "1") ("-w" "20" "-n" "rz")
    ("-w" "3" "-n" "ln") ("-s" "") ("-s" ": ") ("-s" "%n")
    ("-v" "0") ("-v" "-5") ("-v" "-5" "-n" "rz") ("-i" "10") ("-i" "-1")
    ("-i" "0") ("-v" " +7") ("-bp^b") ("-bp1$") ("-bp^$") ("-bpx*")
    ("-bp^[0-9]\\{3\\}$") ("-bpa\\|b") ("-bp\\<o")
    ("-bpa**") ("-hp^h" "-fpoo" "-bptwo")
    ("-d" "\\:") ("-d" "x") ("-d" "foo")))

(defun check-options (name)
  "Check the option sets on the file NAME."
  (loop for options in *option-sets*
        do (apply #'check-args (append options (list name)))))

;; GNU's . does not match a NUL byte, but ours does.  So we use only files
;; without NUL bytes here.
(defun check-dots ()
  "Check patterns with a dot."
  (loop for name in '("numbers" "blanks" "pages" "longlines")
        do (check-args "-bp." name)
           (check-args "-bp\\(.\\)\\1" name)))

(defun check-delimiters ()
  "Check section delimiters with one, several and multibyte characters."
  (check-args "-ha" "-fa" "-d" "x" "one-char")
  (check-args "-ha" "-fa" "-d" "x:" "one-char")
  (check-args "-ha" "-fa" "-d" "foo" "word")
  (check-args "-ha" "-fa" "-d" "é" "wide")
  (check-args "-ha" "-fa" "-d" "é:" "wide")
  (check-args "-d" "x" "-d" "" "one-char")
  ;; GNU nl 9.12 treats empty lines as headers with -d "".  Later versions
  ;; fixed that, so we only use files without empty lines.
  (check-args "-d" "" "one-char")
  (check-args "-d" "" "numbers")
  (check-args "-w" "5000" "one"))

(defparameter *numbers*
  '("" " " "0" "1" "-1" "+1" " 1" "1 " "x" "1x" "1x2" "0x10" "010" "2147483647"
    "2147483648" "9223372036854775807" "9223372036854775808"
    "-9223372036854775808" "-9223372036854775809" "99999999999999999999"
    "-99999999999999999999"))

(defun check-numbers ()
  "Check the arguments of the options that take a number."
  (loop for number in *numbers*
        do (check-args "-v" number "one")
           (check-args "-i" number "numbers")
           (check-args "-ba" "-l" number "blanks")
           ;; A huge width would print gigabytes of spaces.
           (unless (string= number "2147483647")
             (check-args "-w" number "one"))))

(defparameter *command-lines*
  '(("one") ("one" "nonl" "empty") ("one" "nope" "nonl") ("nope" "one")
    ("adir" "one") ("a b" "nope b") ("-ha" "open-a" "open-b" "open-c")
    ("-ba" "-l3" "newline" "newline" "newline")
    ("--body-numbering=a" "--number-format=rz" "--number-width=3" "blanks")
    ("--header-numbering=a" "--footer-numbering=a" "--no-renumber" "pages")
    ("--starting-line-number=4" "--line-increment=4" "blanks")
    ("--join-blank-lines=2" "-ba" "blanks") ("--number-separator" "-x" "one")
    ("--section-delimiter=" "one-char") ("--num" "one") ("one" "-ba")
    ("-babc" "blanks") ("-b" "" "one") ("-b" "x" "one") ("-h" "x" "one")
    ("-f" "x" "one") ("-n" "zz" "one") ("-bx" "-ny" "-Z" "one")
    ("-bz" "-v" "x" "one") ("--nothing" "one") ("-b") ("--body-numbering")
    ("-bp\\(" "one") ("-bp\\)" "one") ("-bp\\" "one")
    ("-bp\\1" "one") ("-bpa\\{2,1\\}" "one") ("-bp[[:foo:]]" "one")
    ("--" "-ba") ("-v" "9223372036854775807" "one")
    ("-v" "9223372036854775807" "blanks")
    ("-p" "-v" "9223372036854775807" "pages")
    ("-v" "9223372036854775807" "-i" "-9223372036854775808" "blanks")))

(defun check-operands ()
  "Check whole command lines, including several files and standard input."
  (loop for args in *command-lines*
        do (apply #'check-args args))
  (check-piped "numbers" "-")
  (check-piped "numbers" "-ba" "-" "one" "-")
  (check-piped "pages" "-ha" "-fa")
  (check-slow "numbers" "-bp7")
  (check-file "numbers" "-" "-"))

(defun check-failures ()
  "Check a full device and a closed standard input."
  (check "nl numbers > /dev/full" '("numbers") :output "/dev/full")
  (check "nl one > /dev/full" '("one") :output "/dev/full")
  (check "nl <&-" '() :input '(:closed))
  (check "nl - - <&-" '("-" "-") :input '(:closed))
  (check "nl one - one <&-" '("one" "-" "one") :input '(:closed)))

;; The number is counted in place and lines are copied in words, so these
;; cover carries, widths around the size of the margin, every line length up to
;; a few words and lines that cross a batch of the input.
(defun make-lengths ()
  "Write the files with lines of many lengths."
  (put "lengths"
       (format nil "~{~a~%~}"
               (loop for n from 0 to 300
                     collect (make-string n :initial-element #\y))))
  (put "batches"
       (format nil "~{~a~%~}"
               (loop for n in '(4095 4096 4097 8191 8192 70000 1 0 65535)
                     collect (make-string n :initial-element #\z)))))

(defun check-counting ()
  "Check numbers that carry, shrink, change sign and get wider."
  (make-lengths)
  (dolist (format '("ln" "rn" "rz"))
    (dolist (width '("1" "3" "6" "55" "63" "64" "70"))
      (check-args "-ba" "-n" format "-w" width "-v" "95" "lengths"))
    (dolist (start '("-1000" "-5" "0" "999990" "9223372036854770000"))
      (dolist (step '("-7" "0" "1" "9" "1000000007"))
        (check-args "-ba" "-n" format "-v" start "-i" step "lengths"))))
  (check-args "-ba" "batches")
  (check-args "-bn" "batches")
  (check-args "-ba" "-s" (make-string 100 :initial-element #\-) "lengths")
  (check-args "-ba" "-s" "123456789" "lengths"))

(defun run-checks ()
  "Write the input files and run every case."
  (make-files)
  (loop for name in *files*
        do (check-options name))
  (check-counting)
  (check-delimiters)
  (check-dots)
  (check-numbers)
  (check-operands)
  (check-failures))

(setf *max-fail-prints* 12)

(with-temp-dir (dir "nl-test-")
  (let ((*dir* dir))
    (run-checks)))

(report-and-exit)
