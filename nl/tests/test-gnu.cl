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
