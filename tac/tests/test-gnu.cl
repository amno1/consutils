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

(defun reversed (text separator before)
  "Return TEXT with its records reversed, one byte to a character."
  (loop with length = (length separator)
        with past = (length text)
        with parts = '()
        for at = (search separator text :from-end t :end2 past)
          then (search separator text :from-end t :end2 at)
        while at
        do (let ((cut (if before at (+ at length))))
             (push (subseq text cut past) parts)
             (setf past cut))
        finally (push (subseq text 0 past) parts)
                (return (format nil "~{~a~}" (nreverse parts)))))

(defun check-long (name text separator)
  "Check SEPARATOR on TEXT, which is written to NAME, against REVERSED."
  (put name text)
  (dolist (before '(nil t))
    (let ((ours (first (run *ours* (append (and before '("-b"))
                                           (list "-s" separator name))))))
      (if (equal ours (reversed text separator before))
          (record-pass)
          (record-fail (format nil "tac ~:[~;-b ~]-s of ~d bytes, ~a"
                               before (length separator) name)
                       "~a" " differs from the reversal in Lisp")))))

(defun check-separators ()
  "Check separators that overlap, are long, or cross a batch or the buffer."
  (dolist (separator '("::" ":::" "ab" "aa" "xyzzy"))
    (check-args "-s" separator "colons")
    (check-args "-b" "-s" separator "colons"))
  (check-args "-s" ":" "-b" "sep-start")
  (dolist (size '(4095 4096 4097 8191 8192 70000 131071 131072 131073))
    (let ((x (make-string size :initial-element #\x)))
      (check-long "across" (format nil "~aab~aaaa~aab" x x x) "ab")
      (check-long "across" (format nil "ab~aaaaa~a" x x) "aa")))
  (check-long "long-sep"
              (format nil "~{~a~}" (loop repeat 3000 collect "<sep>record"))
              "<sep>")
  (let ((head (make-string 5000 :initial-element #\y))
        (tail (make-string 9000 :initial-element #\y))
        (separator (make-string 4000 :initial-element #\y)))
    (check-long "wide-sep" (format nil "~az~a" head tail) separator)))

;;; Command lines

;; An unmatched [ is left out, as cons-re words that error differently.
(defparameter *command-lines*
  '(("one") ("one" "nonl" "empty") ("one" "nope" "nonl") ("nope" "one")
    ("adir" "one") ("a b" "nope b") ("-b" "nonl" "nonl")
    ("-r" "-s" "" "one") ("-r" "-s" "\\(" "one") ("-r" "-s" "\\)" "one")
    ("-r" "-s" "\\" "one")
    ("-r" "-s" "\\1" "one")
    ("-s") ("--separator") ("-x" "one") ("--nothing" "one") ("-bx" "-Z" "one")
    ("--sep=:" "colons") ("--reg" "-s" "a+" "colons") ("--be" "blanks")
    ("--" "-b") ("-s" ":" "-s" "a" "colons") ("one" "-b")
    ("-brs" ":" "colons")))

(defun check-operands ()
  "Check whole command lines, including several files and standard input."
  (loop for args in *command-lines*
        do (apply #'check-args args))
  (check-piped "numbers" "-")
  (check-piped "numbers" "-s" "1" "-" "one" "-")
  (check-piped "random")
  (check-piped "longlines" "-b")
  (check-piped "empty")
  (check-slow "numbers" "-b")
  (check-file "numbers" "-" "-")
  (check-args "/proc/version")
  (check-args "-r" "-s" " +" "/proc/version"))

(defun check-failures ()
  "Check a full device and a closed standard input."
  (check "tac numbers > /dev/full" '("numbers") :output "/dev/full")
  (check "tac one > /dev/full" '("one") :output "/dev/full")
  (check "tac <&-" '() :input '(:closed))
  (check "tac - - <&-" '("-" "-") :input '(:closed))
  (check "tac one - one <&-" '("one" "-" "one") :input '(:closed))
  (check "tac - >&-" '("one") :output :closed))

(defun run-checks ()
  "Write the input files and run every case."
  (make-files)
  (loop for name in *files*
        do (check-options name))
  (check-regexps)
  (check-separators)
  (check-operands)
  (check-failures))

(setf *max-fail-prints* 12)

(with-temp-dir (dir "tac-test-")
  (let ((*dir* dir))
    (run-checks)))

(report-and-exit)
