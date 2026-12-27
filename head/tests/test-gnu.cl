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

;;; Running one program

(defun read-all (stream)
  "Return everything that is left in the character STREAM as a string."
  (with-output-to-string (out)
    (loop with buffer = (make-string 65536)
          for end = (read-sequence buffer stream)
          while (plusp end)
          do (write-string buffer out :end end))))

(defun slurp (name)
  "Return the contents of the test file NAME as a string."
  (bytes->latin1 (read-bytes-file (path name))))

(defun start-feeder (kind name)
  "Start a process that writes the file NAME into a pipe, and return it.
With KIND :SLOW the file is written twice, with a pause in between."
  (sb-ext:run-program
   "/bin/sh"
   (list "-c" (if (eq kind :slow)
                  "cat \"$1\"; sleep 0.1; cat \"$1\""
                  "exec cat \"$1\"")
         "sh" (path name))
   :output :stream :error nil :wait nil :external-format :latin-1))

(defun open-input (kind name)
  "Return a stream to be standard input and the process that feeds it.
KIND is :FILE, :PIPE or :SLOW for the file NAME.  Any other KIND gives no
stream."
  (case kind
    (:file (sb-sys:make-fd-stream
            (sb-posix:open (path name) sb-posix:o-rdonly) :input t))
    ((:pipe :slow)
     (let ((feeder (start-feeder kind name)))
       (values (sb-ext:process-output feeder) feeder)))))

(defun left-over (kind stream)
  "Return what is left of the standard input STREAM, which is of KIND.
For a file that is its position, and for a pipe the unread text."
  (case kind
    (:file (sb-posix:lseek (sb-sys:fd-stream-fd stream) 0 sb-posix:seek-cur))
    (:pipe (read-all stream))))

(defun open-sink (name append)
  "Empty the file NAME and return a stream that writes to it.
With APPEND the file is opened for appending."
  (sb-sys:make-fd-stream
   (sb-posix:open name
                  (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc
                          (if append sb-posix:o-append 0))
                  #o644)
   :output t))

(defun make-sink (output)
  "Return the stream for OUTPUT as RUN takes it, or nil for a pipe."
  (case output
    (:pipe nil)
    ((:file :append) (open-sink (path "out") (eq output :append)))
    (t (open-sink output nil))))

(defun command-line (program args input)
  "Return PROGRAM and ARGS as a list, closing standard input if INPUT says so."
  (if (eq (first input) :closed)
      (list* "/bin/sh" "-c" "exec \"$0\" \"$@\" <&-" program args)
      (cons program args)))

(defun execute (command in sink errors)
  "Run COMMAND and return its piped output and its exit status.
IN and ERRORS are its standard input and error.  Its output goes to SINK, or
through a pipe when SINK is nil."
  (let ((process (sb-ext:run-program (first command) (rest command)
                                     :input in :output (or sink :stream)
                                     :error errors :wait nil
                                     :directory *dir*
                                     :environment *environment*
                                     :external-format :latin-1)))
    (values (if sink "" (read-all (sb-ext:process-output process)))
            (wait-prog process :timeout 30))))

(defun run (program args &key input (output :file) rest)
  "Run PROGRAM with ARGS and return a list of what it did.
INPUT is nil, (:closed), or a kind and a file name for OPEN-INPUT.  OUTPUT is
:FILE, :APPEND, :PIPE or the name of a device.  The list holds the output, the
diagnostics, the exit status, and with REST what was left of the input."
  (multiple-value-bind (in feeder) (open-input (first input) (second input))
    (let ((sink (make-sink output))
          (errors (open-sink (path "err") nil)))
      (unwind-protect
           (multiple-value-bind (piped status)
               (execute (command-line program args input) in sink errors)
             (list (case output
                     (:pipe piped)
                     ((:file :append) (slurp "out"))
                     (t ""))
                   (replace-all (slurp "err") program "head")
                   status
                   (and rest (left-over (first input) in))))
        (close errors)
        (when sink (close sink))
        (when in (close in))
        (when feeder
          (sb-ext:process-wait feeder)
          (sb-ext:process-close feeder))))))

;;; Comparing

(defun excerpt (value start)
  "Return a short part of the string VALUE from START, or VALUE if not one."
  (if (stringp value)
      (subseq value start (min (length value) (+ start 60)))
      value))

(defun differences (gnu ours)
  "Describe where the results GNU and OURS of RUN differ."
  (loop for name in '("stdout" "stderr" "status" "input left")
        for a in gnu
        for b in ours
        for at = (if (and (stringp a) (stringp b)) (or (mismatch a b) 0) 0)
        unless (equal a b)
          collect (format nil "~%  ~a at ~d: GNU ~s, ours ~s"
                          name at (excerpt a at) (excerpt b at))))

(defun check (label args &rest options)
  "Run GNU head and ours with ARGS and record whether they did the same.
LABEL names the case in a failure report.  OPTIONS are passed on to RUN."
  (let ((gnu (apply #'run *gnu* args options))
        (ours (apply #'run *ours* args options)))
    (if (equal gnu ours)
        (record-pass)
        (record-fail label "~{~a~}" (differences gnu ours)))))

(defun label (args &optional file)
  "Return the name of the case that runs head with ARGS, reading FILE."
  (format nil "head~{ ~a~}~@[ < ~a~]" args file))

(defun check-args (&rest args)
  "Check ARGS with nothing on standard input."
  (check (label args) args))

(defun check-file (name &rest args)
  "Check ARGS with the file NAME as standard input, and what is left of it."
  (check (label args name) args :input (list :file name) :rest t))

(defun check-output (name &rest args)
  "Like CHECK-FILE, but what is left of standard input may differ."
  (check (label args name) args :input (list :file name)))

(defun check-piped (name &rest args)
  "Check ARGS with the file NAME coming through a pipe."
  (check (format nil "cat ~a | ~a" name (label args))
         args :input (list :pipe name)))

(defun check-slow (name &rest args)
  "Check ARGS with the file NAME coming through a pipe in two parts."
  (check (format nil "slow ~a | ~a" name (label args))
         args :input (list :slow name)))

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
  (check "head numbers <&-" '("numbers") :input '(:closed)))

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
