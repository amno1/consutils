;;; test-gnu.cl — Compare printenv (argv[1]) with GNU /usr/bin/printenv.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.printenv-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.printenv-gnu)

(defun quoting-style-flag-p (arg)
  (or (starts-with-p arg "--q")
      (starts-with-p arg "--quoting")))

(defun has-quoting-style-p (prog)
  (and prog
       (plusp (length prog))
       (probe-file prog)
       (multiple-value-bind (out err rc)
           (ignore-errors
             (run-prog prog '("--quoting-style=literal")
                       :minimal-env t :locale nil :unset-env '("PATH")))
         (declare (ignore out err))
         (eql rc 0))))

(defun find-locales ()
  (let ((out (list (cons "C" "C"))))
    (multiple-value-bind (loc-out loc-err loc-rc)
        (run-prog "locale" '("-a") :search t)
      (declare (ignore loc-err))
      (when (eql loc-rc 0)
        (let ((have (split-lines loc-out)))
          (dolist (cand '("sv_SE.UTF-8" "en_US.UTF-8" "C.UTF-8"
                          "sv_SE.utf8" "en_US.utf8" "C.utf8"))
            (when (member cand have :test #'string=)
              (push (cons cand cand) out)
              (return))))))
    (nreverse out)))

(defun check-triple (label expected-out expected-err expected-rc actual-out actual-err actual-rc)
  (if (and (string= expected-out actual-out)
           (string= expected-err actual-err)
           (eql expected-rc actual-rc))
      (record-pass)
      (progn
        (incf *failed*)
        (when (<= *failed* *max-fail-prints*)
          (format t "FAIL: ~a~%  expected: (~s ~s ~s)~%  ours    : (~s ~s ~s)~%"
                  label expected-out expected-err expected-rc
                  actual-out actual-err actual-rc)
          (finish-output)))))

(let* ((sb-impl::*default-external-format* :latin-1)
       (args (cli-positional-args))
       (ours (resolve-ours "printenv" "../../bin/printenv" *load-truename* (first args)))
       (gnu "/usr/bin/printenv")
       (candidates (list (sb-ext:posix-getenv "GNU_PRINTENV")
                         (namestring (merge-pathnames "repos/coreutils/src/printenv"
                                                      (user-homedir-pathname)))
                         gnu))
       (oracle (find-if #'has-quoting-style-p candidates)))

  ;; ---- 1. lookup and options ------------------------------------------------
  (let* ((environments (list nil
                             '(("A" . "1"))
                             '(("A" . "1") ("B" . "two words") ("C" . ""))
                             (list '("A" . "x=y") '("AB" . "z")
                                   (cons "B" (format nil "line~cbreak" #\Newline)))
                             '(("A" . "1") ("-n" . "dash") ("0" . "zero") ("HOME" . "/h"))))
         (arglists '(() ("A") ("B") ("A" "B" "C") ("A" "NOPE") ("NOPE") ("A=1") ("A" "A=1")
                     ("AB") ("A" "A") ("-0") ("-0" "A") ("--null" "A" "B") ("--nul" "A")
                     ("--n" "A") ("-0" "-0" "A") ("A" "-0") ("--" "A") ("--" "-n")
                     ("-n") ("-x") ("--foo") ("--null=1") ("--help-x") ("-0x")
                     ("--quoting-style") ("--q=bad" "A") ("--quoting-style=bad")
                     ("--quoting-style=s" "A") ("") ("A" "") ("HOME") ("0") ("-0" "0"))))
    (dolist (env environments)
      (let ((extra (cons '("PATH" . "/usr/bin") env)))
        (dolist (al arglists)
          (unless (some #'quoting-style-flag-p al)
            (check-gnu gnu ours al
                       :canonical "printenv"
                       :strip-version nil
                       :minimal-env t
                       :locale "C"
                       :extra-env extra
                       :label (format nil "lookup env=~s args=~s" env al)))))))

  (check-help-version ours :flags '("--help" "--version"))

  ;; A reasonably full environment, as inherited
  (let* ((pc (sb-ext:posix-getenv "POSIXLY_CORRECT"))
         (extra (when pc (list (cons "POSIXLY_CORRECT" pc)))))
    (check-gnu gnu ours nil
               :canonical "printenv"
               :strip-version nil
               :locale "C"
               :extra-env extra
               :label "full environment")
    (check-gnu gnu ours '("-0")
               :canonical "printenv"
               :strip-version nil
               :locale "C"
               :extra-env extra
               :label "full environment -0"))

  ;; ---- 2. quoting styles ----------------------------------------------------
  (let ((names (list "plain" "has space" "it's" "dq\"x"
                     (format nil "tab~cx" #\Tab)
                     (format nil "nl~cx" #\Newline)
                     "$dollar" "back\\slash"
                     (bytes->latin1 (bytes #xc3 #xa9))
                     "~x" "a'b c"
                     (bytes->latin1 (bytes "a" 1 "b"))
                     "a=b" "q?" "!x" "*" "#x" "x#"
                     (bytes->latin1 (bytes "bell" 7))
                     (bytes->latin1 (bytes "c" 13))
                     (bytes->latin1 (bytes "xx" 127))
                     "-x" "a b\"c"
                     (bytes->latin1 (bytes "caf" #xc3 #xa9 " au lait"))
                     "x y z" "'" "\"" "a\\" "{a}" "a,b" "a%b" "a:b" "a;b" "a&b"
                     "(x)" "[x]" "a|b" "<a>" "^a" "`a`"
                     (format nil "tab~c" #\Tab)
                     (format nil "~clead" #\Tab)
                     "many   spaces"
                     "mixed 'q' \"d\""
                     (bytes->latin1 (bytes "mb" #xe2 #x98 #x83 "x"))))
        (styles '("literal" "shell" "shell-always" "shell-escape" "shell-escape-always"
                  "c" "c-maybe" "escape" "locale" "clocale"))
        (locs (find-locales)))
    (unless oracle
      (format t "no GNU printenv with --quoting-style: quoting comparisons skipped~%"))
    (dolist (pair locs)
      (destructuring-bind (lname . lc) pair
        (when oracle
          (dolist (style styles)
            (unless (and (member style '("locale" "clocale") :test #'string=)
                         (not (string= lc "C")))
              (let ((option (list (concatenate 'string "--quoting-style=" style))))
                (dolist (n names)
                  (check-gnu oracle ours (append option '("V"))
                             :canonical "printenv"
                             :strip-version nil
                             :minimal-env t
                             :locale lc
                             :extra-env (list '("PATH" . "/usr/bin") (cons "V" n))
                             :label (format nil "[~a] ~a ~s" lname style n)))
                (check-gnu oracle ours option
                           :canonical "printenv"
                           :strip-version nil
                           :minimal-env t
                           :locale lc
                           :unset-env '("PATH")
                           :extra-env (list '("A B" . "c d") '("EMPTY" . "")
                                            (cons "T" (format nil "tab~cx" #\Tab)))
                           :label (format nil "[~a] ~a listing" lname style))))))
        ;; Abbreviations and errors of the option
        (flet ((run-ours (argv)
                 (run-prog ours argv
                           :canonical "printenv"
                           :strip-version nil
                           :minimal-env t
                           :locale lc
                           :extra-env '(("PATH" . "/usr/bin") ("V" . "a b")))))
          (multiple-value-bind (o e rc) (run-ours '("--quoting-style=shell-a" "V"))
            (check-triple (format nil "[~a] abbreviation she" lname)
                          (format nil "'a b'~%") "" 0 o e rc))
          (multiple-value-bind (o e rc) (run-ours '("--quoting-style=literal" "V"))
            (check-triple (format nil "[~a] literal" lname)
                          (format nil "a b~%") "" 0 o e rc))
          (multiple-value-bind (o e rc) (run-ours '("-0" "V"))
            (check-triple (format nil "[~a] -0 beats nothing" lname)
                          (bytes->latin1 (bytes "a b" 0)) "" 0 o e rc))
          (multiple-value-bind (o e rc) (run-ours '("-0" "--quoting-style=shell" "V"))
            (check-triple (format nil "[~a] -0 then style" lname)
                          (bytes->latin1 (bytes "'a b'" 0)) "" 0 o e rc))
          (multiple-value-bind (o e rc) (run-ours '("--quoting-style=shell" "-0" "V"))
            (check-triple (format nil "[~a] style then -0" lname)
                          (bytes->latin1 (bytes "a b" 0)) "" 0 o e rc))
          (multiple-value-bind (o e rc) (run-ours '("--quoting-style=bad" "V"))
            (let ((expected-err
                    (format nil
                            "printenv: invalid argument 'bad' for '--quoting-style'~%~
                             Valid arguments are:~%~
                             ~{  - '~a'~%~}~
                             Try 'printenv --help' for more information.~%"
                            '("literal" "shell" "shell-always" "shell-escape"
                              "shell-escape-always" "c" "c-maybe" "escape"
                              "locale" "clocale"))))
              (check-triple (format nil "[~a] bad style" lname)
                            "" expected-err 1 o e rc)))
          (multiple-value-bind (o e rc) (run-ours '("--quoting-style=s" "V"))
            (declare (ignore o e))
            (check-eq (format nil "[~a] ambiguous style" lname) 1 rc))))))

  ;; ---- 3. on a terminal: the default style is shell-escape ------------------
  (flet ((tty-run (cmd extra-env)
           (multiple-value-bind (out err rc)
               (run-prog "script" (list "-qec" cmd "/dev/null")
                         :search t
                         :minimal-env t
                         :locale "C"
                         :extra-env (cons '("PATH" . "/usr/bin") extra-env))
             (declare (ignore err rc))
             (replace-all out (coerce '(#\Return #\Newline) 'string) (string #\Newline)))))
    (check-eq "tty default quotes"
              (format nil "'a b'~%")
              (tty-run (format nil "~a V" ours) '(("V" . "a b"))))
    (check-eq "tty plain value"
              (format nil "plain~%")
              (tty-run (format nil "~a V" ours) '(("V" . "plain"))))
    (check-eq "tty -0 does not quote"
              (bytes->latin1 (bytes "a b" 0))
              (tty-run (format nil "~a -0 V" ours) '(("V" . "a b"))))
    (check-eq "tty QUOTING_STYLE"
              (format nil "\"a b\"~%")
              (tty-run (format nil "~a V" ours) '(("V" . "a b") ("QUOTING_STYLE" . "c"))))
    (check-eq "tty --quoting-style wins"
              (format nil "\"a b\"~%")
              (tty-run (format nil "~a --quoting-style=c V" ours)
                       '(("V" . "a b") ("QUOTING_STYLE" . "shell"))))
    (check-eq "tty literal"
              (format nil "a b~%")
              (tty-run (format nil "~a --quoting-style=literal V" ours) '(("V" . "a b"))))
    (let ((bad (tty-run (format nil "~a V 2>&1" ours)
                        '(("V" . "a b") ("QUOTING_STYLE" . "nonsense")))))
      (check-cond (and (search "ignoring invalid value of environment variable QUOTING_STYLE: 'nonsense'" bad)
                       (search "'a b'" bad))
                  "tty bad QUOTING_STYLE" "got ~s" bad)))

  (report-and-exit))
