;;; test-shellutils.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Verification suite for the shellutils programmatic Common Lisp API.
;;; Run in a clean SBCL:
;;;   run-sbcl.sh --noinform --no-userinit --non-interactive \
;;;     --eval '(require :asdf)' \
;;;     --load shellutils/tests/test-shellutils.cl

(asdf:load-asd (merge-pathnames "../../shellutils.asd" *load-truename*))
(asdf:load-system "shellutils")

(defpackage #:shellutils.tests
  (:use #:cl))

(in-package #:shellutils.tests)

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (name pred &optional detail)
  (if pred
      (incf *passed*)
      (progn
        (incf *failed*)
        (format *error-output* "FAIL: ~a~@[ (~a)~]~%" name detail))))

(defmacro check-equal (name actual expected)
  `(let ((a ,actual) (e ,expected))
     (check ,name (equal a e) (format nil "got ~s, expected ~s" a e))))

(defmacro check-signals (name condition-type &body body)
  `(let ((signaled nil))
     (handler-case (progn ,@body)
       (,condition-type () (setf signaled t)))
     (check ,name signaled "expected condition not signaled")))

;;; 1. Each program has a package of its own with only its functions, and no
;;; command line is loaded.

(defparameter *programs*
  '("arch" "base32" "base64" "basename" "basenc" "cat" "chroot" "cut"
    "date" "dirname" "du" "echo" "env" "expr" "factor" "false" "groups"
    "head" "hostid" "id" "lbracket" "link" "logname" "nice" "nl" "nohup"
    "nproc" "pathchk" "pinky" "printenv" "printf" "pwd" "readlink"
    "runcon" "seq" "sleep" "stat" "stdbuf" "stty" "tac" "tail" "tee" "timeout"
    "true" "tty" "uname" "unlink" "uptime" "users" "wc" "who" "whoami"
    "yes")
  "The programs that have a Lisp package of their own.")

(defparameter *silent*
  '("chroot" "false" "link" "nohup" "pathchk" "sleep" "stdbuf" "timeout"
    "true" "unlink")
  "The programs that write nothing, so have no -string function.")

(defun names-of (program)
  "Return the names that the package of PROGRAM should export."
  (cond ((string= program "lbracket") (list "[" "test"))
        ((member program *silent* :test #'string=) (list program))
        (t (list program (format nil "~a-string" program)))))

(defun exports (package)
  "Return the sorted names of the external symbols of PACKAGE."
  (let ((names '()))
    (do-external-symbols (s package)
      (push (string-downcase (symbol-name s)) names))
    (sort names #'string<)))

(dolist (program *programs*)
  (check-equal (format nil "exports of ~a" program)
               (exports (string-upcase program))
               (sort (names-of program) #'string<))
  (check (format nil "~a.cli not loaded" program)
         (null (find-package (format nil "~:@(~a~).CLI" program)))))

(check "conslib/cli not loaded"
       (not (asdf:component-loaded-p "conslib/cli")))

;;; 2. shellutils exports all of them.
(let ((expected (sort (loop for program in *programs*
                            append (names-of program))
                      #'string<)))
  (do-external-symbols (s :shellutils)
    (check (format nil "fboundp shellutils:~(~a~)" s) (fboundp s)))
  (check-equal "exports of shellutils" (exports "SHELLUTILS") expected))

(defun check-arch-to-du (f1)
  ;; arch
  (let ((a (shellutils:arch)))
    (check "arch non-empty string" (and (stringp a) (plusp (length a)))))
  (check-equal "arch stream"
               (with-output-to-string (s) (shellutils:arch :stream s))
               (format nil "~a~%" (shellutils:arch)))

  ;; basename & dirname
  (check-equal "basename simple" (shellutils:basename "/usr/bin/sort")
               "sort")
  (check-equal "basename suffix"
               (shellutils:basename "include/stdio.h" :suffix ".h")
               "stdio")
  (check-equal "basename batch"
               (shellutils:basename '("/a/b.c" "/d/e.c") :suffix ".c")
               '("b" "e"))
  (check-equal "basename stream"
               (with-output-to-string (s)
                 (shellutils:basename '("/a/b.txt" "/c/d.txt")
                                      :suffix ".txt" :zero t :stream s))
               (format nil "b~Cd~C" #\Nul #\Nul))
  (check-equal "dirname simple" (shellutils:dirname "/usr/bin/sort")
               "/usr/bin")
  (check-equal "dirname list" (shellutils:dirname '("/a/b" "stdio.h"))
               '("/a" "."))

  ;; date
  (check-equal "date epoch utc"
               (shellutils:date :date "@0" :utc t
                                :format "%Y-%m-%d %H:%M:%S" :stream nil)
               "1970-01-01 00:00:00")
  (check "date iso-8601"
         (= (length (shellutils:date :date "2024-02-03" :iso-8601 t
                                     :stream nil)) 10))
  (check "date rfc-3339 stream"
         (search "1970-01-01 00:00:00"
                 (with-output-to-string (s)
                   (shellutils:date :date "@0" :utc t :rfc-3339 :seconds
                                    :stream s))))

  ;; du
  (let ((du-out (with-output-to-string (s)
                  (check-equal "du exit 0"
                               (shellutils:du :files f1 :bytes t
                                              :summarize t :stream s)
                               0))))
    (check "du bytes output"
           (search (format nil "17~C~a" #\Tab f1) du-out))))

(defun check-echo-to-link (f1 f2)
  ;; echo
  (check-equal "echo basic"
               (with-output-to-string (s)
                 (shellutils:echo '("hello" "world") :stream s))
               (format nil "hello world~%"))
  (check-equal "echo -n -e"
               (with-output-to-string (s)
                 (shellutils:echo "a\\tb\\nc\\cignored" :no-newline t
                                  :escapes t :stream s))
               (format nil "a~Cb~%c" #\Tab))

  ;; expr
  (check-equal "expr arithmetic" (shellutils:expr 2 "+" 3 "*" 4) 14)
  (check-equal "expr match" (shellutils:expr "abcdef" ":" "\\(abc\\)")
               "abc")
  (check-signals "expr div-zero signals exit-error" expr.api:exit-error
    (shellutils:expr 1 "/" 0))

  ;; factor
  (check-equal "factor 60" (shellutils:factor 60 :stream nil) '(2 2 3 5))
  (check-equal "factor exponents"
               (shellutils:factor 60 :exponents t :stream nil)
               '((2 . 2) (3 . 1) (5 . 1)))
  (check-equal "factor stream"
               (with-output-to-string (s)
                 (shellutils:factor 30 :stream s))
               (format nil "30: 2 3 5~%"))

  ;; true & false
  (check-equal "true returns t" (shellutils:true "ignored") t)
  (check-equal "false returns nil" (shellutils:false "ignored") nil)

  ;; groups & id & whoami & logname & hostid
  (let ((gs (shellutils:groups :stream nil)))
    (check "groups returns non-empty list"
           (and (listp gs) (plusp (length gs)))))
  (let ((uid (shellutils:id :user t :stream nil)))
    (check-equal "id -u matches getuid" uid (sb-posix:getuid)))
  (let ((un (shellutils:id :user t :name t :stream nil)))
    (check-equal "whoami matches id -un" (shellutils:whoami) un))
  (let ((hid (shellutils:hostid)))
    (check "hostid 8 hex chars" (and (stringp hid) (= (length hid) 8))))
  ;; logname may succeed or signal "no login name" in non-tty containers
  (handler-case
      (check "logname string" (stringp (shellutils:logname)))
    (error (e)
      (check "logname non-login error clean"
             (search "logname" (princ-to-string e)))))

  ;; link & unlink
  (check-equal "link returns t" (shellutils:link f1 f2) t)
  (check "link target exists" (probe-file f2))
  (check-signals "link onto an existing name" error (shellutils:link f1 f2))
  (check-equal "unlink returns t" (shellutils:unlink f2) t)
  (check "unlink removed" (null (probe-file f2))))

(defun check-readlink-to-pwd (f1 sym)
  ;; readlink
  (sb-posix:symlink f1 sym)
  (check-equal "readlink raw" (shellutils:readlink sym) f1)
  (check-equal "readlink canonical"
               (shellutils:readlink sym :canonicalize-existing t)
               (or (namestring (truename f1)) f1))

  ;; nproc
  (check "nproc >= 1" (>= (shellutils:nproc) 1))
  (check "nproc all >= current"
         (>= (shellutils:nproc :all t) (shellutils:nproc)))

  ;; pathchk
  (check-equal "pathchk valid" (shellutils:pathchk '("foo/bar" "baz")) t)
  (multiple-value-bind (ok bad)
      (shellutils:pathchk '("-bad" "") :extra-portability t)
    (check-equal "pathchk invalid ok=nil" ok nil)
    (check-equal "pathchk invalid list" bad '("-bad" "")))

  ;; printenv & env
  (let ((p (shellutils:printenv :variables "PATH" :stream nil)))
    (check "printenv PATH string" (or (null p) (stringp p))))
  (let ((env-list (shellutils:env :ignore-environment t
                                  :set '("A=1" "B=2") :stream nil)))
    (check-equal "env build vector" env-list '("A=1" "B=2")))
  (let ((env-unset (shellutils:env :unset "PATH" :set "SHELLUTILS_NEW=1"
                                   :stream nil)))
    (check "env unset removes PATH"
           (null
            (find-if (lambda (e) (eql 0 (search "PATH=" e))) env-unset)))
    (check "env set adds SHELLUTILS_NEW"
           (member "SHELLUTILS_NEW=1" env-unset :test #'string=)))
  (check-equal "env exec subprocess"
               (shellutils:env :ignore-environment t
                               :set "SHELLUTILS_X=99"
                               :command '("/bin/sh" "-c"
                                          "test \"$SHELLUTILS_X\" = 99"))
               0)

  ;; printf
  (let* ((captured nil)
         (res (with-output-to-string (s)
                (let ((*standard-output* s))
                  (setf captured (shellutils:printf "%s=%04d" "x" 7))))))
    (check-equal "printf return" captured "x=0007")
    (check-equal "printf output" res "x=0007"))

  ;; pwd
  (let ((d (shellutils:pwd)))
    (check "pwd non-empty" (and (stringp d) (char= (char d 0) #\/)))))

(defun check-seq-to-test (f1 f2 f3)
  ;; seq
  (check-equal "seq 1..4"
               (with-output-to-string (s)
                 (shellutils:seq 4 :separator "," :stream s))
               (format nil "1,2,3,4~%"))
  (check-equal "seq width format"
               (with-output-to-string (s)
                 (shellutils:seq '(2 2 6) :equal-width t :stream s))
               (format nil "2~%4~%6~%"))

  ;; sleep
  (check-equal "sleep 0.01" (shellutils:sleep 0.005 "0.005s") t)

  ;; stat
  (let ((out (with-output-to-string (s)
               (check-equal "stat single"
                            (shellutils:stat f1 :format "%s" :stream s)
                            t))))
    (check-equal "stat size output" out (format nil "17~%")))
  (let ((fs-out (with-output-to-string (s)
                  (check-equal "stat -f"
                               (shellutils:stat f1 :file-system t
                                                :terse t :stream s)
                               t))))
    (check "stat -f output non-empty" (plusp (length fs-out))))

  ;; head
  (with-open-file (out f3 :direction :output :if-exists :supersede
                          :if-does-not-exist :create)
    (format out "one~%two~%"))
  (check-equal "head lines"
               (with-output-to-string (s)
                 (shellutils:head f3 :lines 1 :stream s))
               (format nil "one~%"))
  (check-equal "head all but last bytes"
               (with-output-to-string (s)
                 (shellutils:head f3 :bytes -4 :stream s))
               (format nil "one~%"))

  ;; tail
  (check-equal "tail lines"
               (with-output-to-string (s)
                 (shellutils:tail f3 :lines 1 :stream s))
               (format nil "two~%"))
  (check-equal "tail from the second line"
               (with-output-to-string (s)
                 (shellutils:tail f3 :lines 2 :from-start t :stream s))
               (format nil "two~%"))
  (check-equal "tail bytes"
               (with-output-to-string (s)
                 (shellutils:tail f3 :bytes 2 :stream s))
               (format nil "o~%"))

  ;; head-string
  (let ((text (format nil "one~%two~%three")))
    (check-equal "head-string first line"
                 (shellutils:head-string text :lines 1)
                 (format nil "one~%"))
    (check-equal "head-string all but the last line"
                 (shellutils:head-string text :lines -1)
                 (format nil "one~%two~%"))
    (check-equal "head-string bytes"
                 (shellutils:head-string text :bytes 2)
                 "on")
    (check-equal "head-string cut character"
                 (shellutils:head-string "åa" :bytes 1)
                 "?")
    (check "head-string octets"
           (equalp (shellutils:head-string
                    (coerce #(1 10 2 10) '(vector (unsigned-byte 8))) :lines 1)
                   #(1 10))))
  ;; It must give what HEAD gives for a file with the same text.
  (dolist (text (list "" "a" (format nil "a~%") (format nil "~%~%")
                      (format nil "one~%two~%three")
                      (format nil "one~%two~%three~%")
                      (format nil "a~cb~cc" #\Nul #\Nul)))
    (with-open-file (out f3 :direction :output :if-exists :supersede)
      (write-string text out))
    (dolist (count '(-9 -2 -1 0 1 2 9))
      (dolist (options (list (list :lines count)
                             (list :bytes count)
                             (list :lines count :zero-terminated t)))
        (check-equal (format nil "head-string as head ~s ~s" text options)
                     (apply #'shellutils:head-string text options)
                     (with-output-to-string (s)
                       (apply #'shellutils:head f3 :stream s options))))))

  ;; tail-string
  (let ((text (format nil "one~%two~%three")))
    (check-equal "tail-string last line"
                 (shellutils:tail-string text :lines 1)
                 "three")
    (check-equal "tail-string from the second line"
                 (shellutils:tail-string text :lines 2 :from-start t)
                 (format nil "two~%three"))
    (check-equal "tail-string bytes"
                 (shellutils:tail-string text :bytes 3)
                 "ree")
    (check-equal "tail-string no lines"
                 (shellutils:tail-string text :lines 0)
                 "")
    (check-equal "tail-string more lines than there are"
                 (shellutils:tail-string text :lines 9)
                 text)
    (check-equal "tail-string of nothing"
                 (shellutils:tail-string "" :lines 3)
                 "")
    (check-equal "tail-string cut character"
                 (shellutils:tail-string "aå" :bytes 1)
                 "?")
    (check "tail-string octets"
           (equalp (shellutils:tail-string
                    (coerce #(1 10 2 10) '(vector (unsigned-byte 8))) :lines 1)
                   #(2 10))))
  ;; It must give what TAIL gives for a file with the same text.
  (dolist (text (list "" "a" (format nil "a~%") (format nil "~%~%")
                      (format nil "one~%two~%three")
                      (format nil "one~%two~%three~%")
                      (format nil "a~cb~cc" #\Nul #\Nul)))
    (with-open-file (out f3 :direction :output :if-exists :supersede)
      (write-string text out))
    (dolist (count '(0 1 2 3 9))
      (dolist (options (list (list :lines count)
                             (list :lines count :from-start t)
                             (list :bytes count)
                             (list :bytes count :from-start t)
                             (list :lines count :zero-terminated t)))
        (check-equal (format nil "tail-string as tail ~s ~s" text options)
                     (apply #'shellutils:tail-string text options)
                     (with-output-to-string (s)
                       (apply #'shellutils:tail f3 :stream s options))))))

  ;; tee
  (let ((tout (with-output-to-string (s)
                (check-equal "tee write"
                             (shellutils:tee
                              f3 :input (format nil "line1~%") :stream s)
                             t))))
    (check-equal "tee stdout" tout (format nil "line1~%"))
    (check-equal "tee append"
                 (shellutils:tee f3 :input (format nil "line2~%")
                                 :append t :stream nil)
                 t)
    (with-open-file (in f3)
      (check-equal "tee file line 1" (read-line in) "line1")
      (check-equal "tee file line 2" (read-line in) "line2")))

  ;; test & [
  (check-equal "test -f true" (shellutils:test "-f" f1) t)
  (check-equal "test -f false" (shellutils:test "-f" f2) nil)
  (check-equal "[ -s ]" (shellutils:[ "-s" f1 "]") t)
  (check-signals "[ missing ]" error (shellutils:[ "-f" f1)))

(defun check-timeout-to-uname (tmp-dir)
  ;; timeout & nice & nohup & stdbuf & chroot & runcon
  (check-equal "timeout fast command" (shellutils:timeout 2 '("true")) 0)
  (check-equal "timeout expired" (shellutils:timeout 0.05 '("sleep" "5"))
               124)
  (check "nice query integer" (integerp (shellutils:nice)))
  (check-equal "nice exec"
               (shellutils:nice :command '("true") :adjustment 1) 0)
  (check-equal "nohup exec" (shellutils:nohup '("true") tmp-dir) 0)
  (check-equal "stdbuf exec"
               (shellutils:stdbuf '("true") :output "0"
                                  :program-path (namestring
                                                 (merge-pathnames
                                                  "../../bin/multi/stdbuf"
                                                  *load-truename*)))
               0)
  ;; chroot non-existent dir fails in child cleanly with 125
  (check-equal "chroot bad root child status"
               (shellutils:chroot
                (concatenate 'string tmp-dir "no-such-root")
                :command '("true"))
               125)
  ;; runcon on non-SELinux host signals cleanly instead of killing host
  (handler-case
      (let ((ctx (shellutils:runcon)))
        (check "runcon context string" (stringp ctx)))
    (error (e)
      (check "runcon clean non-selinux error"
             (search "runcon" (princ-to-string e)))))

  ;; tty & stty
  (multiple-value-bind (name is-tty) (shellutils:tty :silent t)
    (check "silent tty looks up no name"
           (and (null name) (member is-tty '(t nil)))))
  (handler-case
      (shellutils:stty :all t :stream (make-string-output-stream))
    (error (e)
      (check "stty non-tty error without host exit"
             (search "stty" (princ-to-string e)))))

  ;; uname
  (multiple-value-bind (u alist) (shellutils:uname :all t :stream nil)
    (check "uname all non-empty"
           (and (stringp u) (plusp (length u)) (consp alist)))))

(defun check-cat-to-yes (f1)
  ;; cat, base64, base32, basenc, wc
  (check-equal "cat -n stream"
               (with-output-to-string (s)
                 (check-equal "cat rc"
                              (shellutils:cat f1 :number t :stream s) 0))
               (format nil "     1~c~a~%" #\Tab "hello shellutils"))
  (check-equal "base64 stream"
               (with-output-to-string (s)
                 (check-equal "base64 rc"
                              (shellutils:base64 f1 :stream s) 0))
               (format nil "aGVsbG8gc2hlbGx1dGlscwo=~%"))
  (check-equal "basenc --base16 stream"
               (with-output-to-string (s)
                 (check-equal "basenc rc" (shellutils:basenc
                                           f1 :base16 t :stream s) 0))
               (format nil "68656C6C6F207368656C6C7574696C730A~%"))
  (multiple-value-bind (wc-res wc-err)
      (shellutils:wc f1 :lines t :words t :bytes t)
    (check "wc no error" (not wc-err))
    (check-equal "wc counts" (first wc-res) (list 1 2 17 f1)))

  ;; uptime, users, who, pinky
  (check "uptime clean"
         (integerp
          (shellutils:uptime :stream (make-string-output-stream))))
  (handler-case
      (let ((us (shellutils:users :stream (make-string-output-stream))))
        (check "users list" (listp us)))
    (error (e)
      (check "users missing utmp error clean"
             (search "users" (princ-to-string e)))))
  (check "who clean"
         (integerp (shellutils:who :stream (make-string-output-stream))))
  (check "pinky clean"
         (integerp
          (shellutils:pinky :stream (make-string-output-stream))))

  ;; yes
  (check-equal "yes count 3"
               (with-output-to-string (s)
                 (shellutils:yes :operands '("hi" "there") :count 3
                                 :stream s))
               (format nil "hi there~%hi there~%hi there~%")))

;;; Checks for text outside Latin-1, streams of other kinds, and arguments
;;; that were once let through.
(defun check-text-and-streams (f1)
  (let ((wide (format nil "a~a~a" (code-char #xe9) (code-char #x20ac))))
    (check-equal "echo -e keeps wide characters"
                 (shellutils:echo wide :escapes t :no-newline t :stream nil)
                 wide)
    (check-equal "tee string keeps wide characters"
                 (with-output-to-string (s)
                   (shellutils:tee nil :input wide :stream s))
                 wide)
    (with-input-from-string (in wide)
      (check-equal "tee from a character stream"
                   (with-output-to-string (s)
                     (shellutils:tee nil :input in :stream s))
                   wide))
    (check-equal "printf keeps wide characters"
                 (shellutils:printf "%s" wide :stream nil)
                 wide))
  (check-equal "factor several on a line"
               (with-input-from-string (*standard-input* "12 15")
                 (shellutils:factor nil :stream nil))
               '((2 2 3) (3 5)))
  (check-equal "yes count past one buffer"
               (length (with-output-to-string (s)
                         (shellutils:yes :count 10000 :stream s)))
               20000)
  (check-equal "cat with no stream" (shellutils:cat f1 :stream nil) 0)
  (check-equal "cat of a file into a string"
               (with-output-to-string (s) (shellutils:cat f1 :stream s))
               (format nil "hello shellutils~%"))
  (check-signals "tee output-error exit" error
    (shellutils:tee "/nonexistent/x" :input "a" :stream nil
                                     :output-error "exit"))
  (check-signals "timeout negative duration" error
    (shellutils:timeout -1 '("true")))
  (check-signals "stdbuf line buffered input" error
    (shellutils:stdbuf '("true") :input "L"))
  (check-signals "env bad signal" error
    (shellutils:env :command '("true") :ignore-signal "NOSUCH")))

(defun check-cut (tmp-dir)
  (let ((csv (concatenate 'string tmp-dir "cut.csv"))
        (ws  (concatenate 'string tmp-dir "cut.ws")))
    (unwind-protect
         (progn
           (with-open-file (out csv :direction :output :if-exists :supersede)
             (format out "a,b,c,d~%1,2,3,4~%nodelim~%"))
           (with-open-file (out ws :direction :output :if-exists :supersede)
             (format out "  one   two   three   four  ~%"))
           (check-equal "cut csv fields"
                        (with-output-to-string (s)
                          (check-equal "cut exit 0"
                                       (shellutils:cut csv :delimiter #\,
                                                       :fields "2,4" :stream s)
                                       0))
                        (format nil "b,d~%2,4~%nodelim~%"))
           (check-equal "cut csv suppress + output-delimiter"
                        (with-output-to-string (s)
                          (shellutils:cut csv :delimiter "," :fields "1,3"
                                          :output-delimiter ":" :only-delimited t
                                          :stream s))
                        (format nil "a:c~%1:3~%"))
           (check-equal "cut bytes complement"
                        (with-output-to-string (s)
                          (shellutils:cut csv :bytes "1-2" :complement t
                                          :output-delimiter "-" :stream s))
                        (format nil "b,c,d~%2,3,4~%delim~%"))
           (check-equal "cut whitespace trimmed"
                        (with-output-to-string (s)
                          (shellutils:cut ws :whitespace :trimmed
                                          :fields "2,4" :stream s))
                        (format nil "two	four~%"))
           (check-signals "cut no list error" error
             (shellutils:cut csv))
           (check-signals "cut two lists error" error
             (shellutils:cut csv :bytes "1" :fields "1"))
           (check-signals "cut delim+whitespace error" error
             (shellutils:cut csv :fields "1" :delimiter "," :whitespace t))
           (check-signals "cut bad range error" error
             (shellutils:cut csv :fields "3-1"))
           ;; cut-string (strings, UTF-8, octet vectors, empty, multi-chunk)
           (check-equal "cut-string empty"
                        (shellutils:cut-string "" :bytes "1-3")
                        "")
           (check-equal "cut-string csv fields"
                        (shellutils:cut-string
                         (format nil "a,b,c,d~%1,2,3,4~%nodelim~%")
                         :delimiter "," :fields "2,4")
                        (format nil "b,d~%2,4~%nodelim~%"))
           (check-equal "cut-string no trailing nl"
                        (shellutils:cut-string "a,b,c,d"
                                               :delimiter #\, :fields "2,4")
                        (format nil "b,d~%"))
           (check-equal "cut-string bytes complement"
                        (shellutils:cut-string (format nil "abcdef~%")
                                               :bytes "1-2" :complement t)
                        (format nil "cdef~%"))
           (check-equal "cut-string utf8 chars"
                        (shellutils:cut-string (format nil "åäöé~%")
                                               :chars "2-4" :utf8 t)
                        (format nil "äöé~%"))
           (check-equal "cut-string utf8 delim"
                        (shellutils:cut-string (format nil "a—b—c~%")
                                               :delimiter "—" :fields "1,3"
                                               :output-delimiter "·" :utf8 t)
                        (format nil "a·c~%"))
           (check-equal "cut-string utf8 latin1-range delim char"
                        (shellutils:cut-string "aéb" :fields "1"
                                               :delimiter #\é :utf8 t)
                        (format nil "a~%"))
           (check "cut-string utf8 latin1-range out-delim bytes"
                  (equalp (shellutils:cut-string
                           (sb-ext:string-to-octets "a,b" :external-format :utf-8)
                           :delimiter "," :fields "1,2"
                           :output-delimiter "§" :utf8 t)
                          (sb-ext:string-to-octets (format nil "a§b~%")
                                                   :external-format :utf-8)))
           (check-equal "cut-string integer range spec"
                        (shellutils:cut-string "a:b" :fields 2 :delimiter ":")
                        (format nil "b~%"))
           (check-equal "dirname single pathname"
                        (shellutils:dirname #P"/usr/bin/sort")
                        "/usr/bin")
           (check-equal "pinky :stream nil suppresses output"
                        (with-output-to-string (*standard-output*)
                          (shellutils:pinky :stream nil))
                        "")
           (check-equal "who :stream nil suppresses output"
                        (with-output-to-string (*standard-output*)
                          (shellutils:who :stream nil))
                        "")
           (check-equal "yes :stream nil returns nil"
                        (shellutils:yes :stream nil)
                        nil)
           (let ((tf (concatenate 'string tmp-dir "tee_leak.txt")))
             (check-signals "tee :output-error :exit unwinds cleanly"
                            error
                            (shellutils:tee (list tf "/nonexistent/dir/x")
                                            :input "x" :stream nil
                                            :output-error :exit))
             (ignore-errors (sb-posix:unlink tf)))
           (check-equal "cut-string whitespace trimmed"
                        (shellutils:cut-string (format nil "  one  two  three  ~%")
                                               :whitespace :trimmed :fields "2")
                        (format nil "two~%"))
           (let* ((in (sb-ext:string-to-octets (format nil "x:y:z~%")
                                               :external-format :utf-8))
                  (out (shellutils:cut-string in :delimiter ":" :fields "2")))
             (check "cut-string returns ub8-vector for octet input"
                    (typep out '(simple-array (unsigned-byte 8) (*))))
             (check-equal "cut-string octet result"
                          (sb-ext:octets-to-string out :external-format :utf-8)
                          (format nil "y~%")))
           ;; > 128 KiB output forcing multiple outbuf flushes
           (let* ((line (format nil "aa,bbbbbbbb,cc~%"))
                  (n 18000)
                  (big (with-output-to-string (s)
                         (dotimes (_ n) (write-string line s))))
                  (got (shellutils:cut-string big :delimiter "," :fields "2")))
             (check-equal "cut-string multi-flush length"
                          (length got) (* n 9))))
      (ignore-errors (sb-posix:unlink csv))
      (ignore-errors (sb-posix:unlink ws)))))

(defun check-stat-default (f1)
  (let ((out (with-output-to-string (s)
               (shellutils:stat f1 :stream s))))
    (check "stat default format quotes the name and shows birth"
           (and (search "  File: " out) (search " Birth: " out)))
    (check "stat default ends one line"
           (not (search (format nil "~%~%") out)))))

;;; The -string functions give what the program writes.

(defmacro check-string (name string-call call)
  "Check that STRING-CALL returns what CALL writes to the stream OUT."
  `(check-equal ,name ,string-call (with-output-to-string (out) ,call)))

(defun check-strings (f1)
  (check-string "arch-string" (shellutils:arch-string)
                (shellutils:arch :stream out))
  (check-string "basename-string"
                (shellutils:basename-string '("/a/b" "/c/d") :zero t)
                (shellutils:basename '("/a/b" "/c/d") :zero t :stream out))
  (check-string "dirname-string" (shellutils:dirname-string "/a/b")
                (shellutils:dirname "/a/b" :stream out))
  (check-string "du-string"
                (shellutils:du-string :files f1 :bytes t)
                (shellutils:du :files f1 :bytes t :stream out))
  (check-string "factor-string" (shellutils:factor-string '(12 7))
                (shellutils:factor '(12 7) :stream out))
  (check-string "hostid-string" (shellutils:hostid-string)
                (shellutils:hostid :stream out))
  (check-string "pwd-string" (shellutils:pwd-string)
                (shellutils:pwd :stream out))
  (check-string "seq-string" (shellutils:seq-string 3)
                (shellutils:seq 3 :stream out))
  (check-string "stat-string" (shellutils:stat-string f1 :format "%n %s")
                (shellutils:stat f1 :format "%n %s" :stream out))
  (check-string "uname-string" (shellutils:uname-string :all t)
                (shellutils:uname :all t :stream out))
  (check-equal "echo-string" (shellutils:echo-string '("a" "b"))
               (format nil "a b~%"))
  (check-equal "expr-string" (shellutils:expr-string 2 "+" 3)
               (format nil "5~%"))
  (check-equal "printf-string" (shellutils:printf-string "%d-%s" 7 "x")
               "7-x")
  (check-equal "yes-string" (shellutils:yes-string 2 :operands "a")
               (format nil "a~%a~%"))
  (check-signals "env-string refuses a command" error
    (shellutils:env-string :command "true")))

(defun check-filter-strings (f1)
  "Check that the programs which read files give the same for a string."
  (let ((text (format nil "one two~%~%~%åäö~%")))
    (with-open-file (out f1 :direction :output :if-exists :supersede
                            :external-format :utf-8)
      (write-string text out))
    (check-string "cat-string"
                  (shellutils:cat-string text :number t :squeeze-blank t)
                  (shellutils:cat f1 :number t :squeeze-blank t :stream out))
    (check-string "base64-string" (shellutils:base64-string text)
                  (shellutils:base64 f1 :stream out))
    (check-string "base32-string" (shellutils:base32-string text :wrap 0)
                  (shellutils:base32 f1 :wrap 0 :stream out))
    (check-string "basenc-string"
                  (shellutils:basenc-string text :base16 t)
                  (shellutils:basenc f1 :base16 t :stream out))
    (check-equal "base64-string decodes"
                 (shellutils:base64-string (shellutils:base64-string text)
                                           :decode t)
                 text)
    (check "base64-string of octets gives octets"
           (equalp (shellutils:base64-string
                    (coerce #(0 255) '(vector (unsigned-byte 8))))
                   (map 'vector #'char-code (format nil "AP8=~%"))))
    (check-equal "wc-string" (shellutils:wc-string text)
                 (format nil "4 3 ~d~%"
                         (length (sb-ext:string-to-octets
                                  text :external-format :utf-8))))
    (check-equal "tee-string" (shellutils:tee-string text nil) text)))

;;; 3. Functional checks across all 44 utilities
(let ((tmp-dir (format nil "/tmp/shellutils_test_~d/" (sb-posix:getpid))))
  (ensure-directories-exist tmp-dir)
  (unwind-protect
       (let ((f1 (concatenate 'string tmp-dir "file1.txt"))
             (f2 (concatenate 'string tmp-dir "file2.txt"))
             (f3 (concatenate 'string tmp-dir "file3.txt"))
             (sym (concatenate 'string tmp-dir "sym1")))
         (with-open-file (out f1 :direction :output :if-exists :supersede)
           (format out "hello shellutils~%"))

         (check-arch-to-du f1)
         (check-echo-to-link f1 f2)
         (check-readlink-to-pwd f1 sym)
         (check-seq-to-test f1 f2 f3)
         (check-timeout-to-uname tmp-dir)
         (check-cat-to-yes f1)
         ;; The tee checks above leave more than one line in F1.
         (with-open-file (out f1 :direction :output :if-exists :supersede)
           (format out "hello shellutils~%"))
         (check-text-and-streams f1)
         (check-cut tmp-dir)
         (check-stat-default f1)
         (check-strings f1)
         (check-filter-strings f1))
    (ignore-errors (sb-posix:unlink (concatenate 'string tmp-dir "sym1")))
    (ignore-errors (sb-posix:unlink (concatenate 'string tmp-dir "file1.txt")))
    (ignore-errors (sb-posix:unlink (concatenate 'string tmp-dir "file2.txt")))
    (ignore-errors (sb-posix:unlink (concatenate 'string tmp-dir "file3.txt")))
    (ignore-errors (sb-posix:unlink (concatenate 'string tmp-dir "nohup.out")))
    (ignore-errors (sb-posix:rmdir tmp-dir))))

(format t "~%~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1) :abort t)
