;;; test-gnu.cl — Compare the env program (argv[1]) with GNU env.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.env-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.env-gnu)

(sb-alien:define-alien-routine ("signal" %c-signal) sb-alien:unsigned-long
  (signum sb-alien:int)
  (handler sb-alien:unsigned-long))

(defmacro with-default-sigpipe (&body body)
  (let ((old (gensym "OLD-SIGPIPE")))
    `(let ((,old (%c-signal sb-posix:sigpipe 0)))
       (unwind-protect
            (progn ,@body)
         (%c-signal sb-posix:sigpipe ,old)))))

(defun sort-lines-transform (out err rc which-prog)
  (declare (ignore which-prog))
  (values (format nil "~{~a~^~%~}" (sort (split-lines out) #'string<))
          err rc))

(defun run-on-pty (prog args &key extra-env)
  (multiple-value-bind (master slave) (open-pty)
    (let ((s-stream nil)
          (proc nil)
          (env-list (build-env :minimal-env t :extra-env extra-env :locale "C")))
      (unwind-protect
           (progn
             (setf s-stream (sb-sys:make-fd-stream slave :output t :auto-close t
                                                   :external-format :latin-1))
             (setf slave nil)
             (setf proc (sb-ext:run-program prog args
                                            :environment env-list
                                            :output s-stream
                                            :error (make-string-output-stream)
                                            :wait nil
                                            :external-format :latin-1))
             (close s-stream)
             (setf s-stream nil)
             (let ((buf (make-array 1024 :element-type '(unsigned-byte 8)))
                   (acc (make-array 0 :element-type '(unsigned-byte 8)
                                      :adjustable t :fill-pointer 0)))
               (sb-sys:with-pinned-objects (buf)
                 (loop
                   (let ((n (handler-case (sb-posix:read master (sb-sys:vector-sap buf) 1024)
                              (sb-posix:syscall-error () 0))))
                     (when (<= n 0) (return))
                     (dotimes (i n)
                       (vector-push-extend (aref buf i) acc)))))
               (values (bytes->latin1 acc) (wait-prog proc))))
        (when s-stream (ignore-errors (close s-stream)))
        (close-fd slave)
        (close-fd master)))))

(let* ((args (cli-positional-args))
       (ours (resolve-ours "env" "../../bin/env" *load-truename* (first args)))
       (gnu "/usr/bin/env"))
  (flet ((check-env (argv &key extra-env clean-env cwd stdin label sort-lines)
           (with-default-sigpipe
             (check-gnu gnu ours argv
                        :canonical "env"
                        :extra-env extra-env
                        :minimal-env clean-env
                        :cwd cwd
                        :stdin stdin
                        :label label
                        :transform-fn (when sort-lines #'sort-lines-transform))))
         (assert-ours (argv &key expected-out (expected-rc 0) extra-env stdin label)
           (multiple-value-bind (out err rc)
               (run-prog ours argv
                         :minimal-env t
                         :extra-env extra-env
                         :stdin stdin
                         :canonical "env")
             (let ((ok (and (eql rc expected-rc)
                            (or (null expected-out) (string= out expected-out)))))
               (check-cond ok (or label "ours-only")
                           "~s rc=~a (exp ~a) out=~s err=~s"
                           argv rc expected-rc out err)))))

    ;; 1. Printing environment
    (check-env '("-i") :clean-env t :label "empty env")
    (check-env '("-") :clean-env t :label "dash empty env")
    (check-env '("-i" "A=1" "B=2") :clean-env t :label "set in empty env")
    (check-env '("-i" "A=1" "B=2" "A=3") :clean-env t :label "override in empty env")
    (check-env (list "-0" "-i" "A=1" (format nil "B=2~%3")) :clean-env t :label "-0 output")
    (check-env '("-u" "PATH" "-i" "A=1") :clean-env t :label "-i ignores -u")
    (check-env '("-u" "LC_ALL" "FOO=bar") :clean-env t :sort-lines t :label "-u and set")
    (check-env '("-u" "") :clean-env t :label "-u empty")
    (check-env '("-u" "A=B") :clean-env t :label "-u equals")

    ;; 2. Executing commands
    (check-env '("-i" "/bin/sh" "-c" "echo hi") :clean-env t :label "exec sh")
    (check-env '("-i" "true") :clean-env t :label "exec true without PATH")
    (check-env '("-i" "PATH=/nonexistent" "true") :clean-env t :label "exec true bad PATH")
    (check-env '("-a" "my_argv0" "/bin/sh" "-c" "echo $0") :clean-env t :label "-a argv0")
    (check-env '("-C" "/tmp" "pwd") :clean-env t :label "-C /tmp")
    (check-env '("-C" "/nonexistent_dir_xyz" "true") :clean-env t :label "-C missing")
    (check-env '("/bin/sh" "-c" "exit 42") :clean-env t :label "exit 42")
    (check-env '("/nonexistent_prog_xyz") :clean-env t :label "127 enoent")
    (check-env '("/etc") :clean-env t :label "126 cannot invoke")
    (check-env '("foo bar") :clean-env t :label "shebang space hint")
    (check-env '("-i true") :clean-env t :label "shebang option space hint")

    ;; 3. Usage errors (all exit 125)
    (dolist (bad '(("-x")
                   ("--foo")
                   ("--help=1")
                   ("-0" "true")
                   ("-C" "/tmp")
                   ("-a" "foo")
                   ("-C" "/tmp" "A=1")
                   ("-a" "foo" "A=1")
                   ("-0" "A=1" "true")))
      (check-env bad :clean-env t :label "usage err"))

    ;; 4. -S / --split-string
    (dolist (sc (list '("-S" "A=1 B=2 /bin/sh -c 'echo $A:$B'")
                      '("-S" "-i X='hello world' Y=\"a\\nb\" /bin/sh -c 'printf \"%s|%s\" \"$X\" \"$Y\"'")
                      (list "-S" (format nil "-i A=1\\#2 B=3 #comment here~% /bin/sh -c 'echo $A $B'"))
                      '("-S" "-i A=1\\_B=2 /bin/sh -c 'echo $A $B'")
                      '("-S" "-i A=\"1\\_2\" /bin/sh -c 'echo $A'")
                      '("-S" "-i A=1\\cignored /bin/sh -c 'echo $A'")
                      '("-S" "A=${PATH} /bin/sh -c 'test -n \"$A\" && echo ok'")
                      '("-S" "A=${UNSET_VAR_XYZ} /bin/sh -c 'echo x${A}y'")
                      '("-S" "A=1 B=2" "C=3")
                      '("-S" "unclosed 'quote")
                      '("-S" "bad\\")
                      '("-S" "bad\\q")
                      '("-S" "\"bad\\c\"")
                      '("-S" "$BAD")
                      '("-v" "-u" "NOSUCH" "-S" "A=${NOSUCH} B=1" "/bin/sh" "-c" "echo $B")))
      (check-env sc :clean-env t :label "split-string"))

    ;; 5. Signal handling
    (dolist (sg '(("--block-signal=INT,QUIT" "--list-signal-handling" "true")
                  ("--block-signal=PIPE" "--default-signal=PIPE" "--list-signal-handling" "true")
                  ("--ignore-signal=USR1,12" "--list-signal-handling" "true")
                  ("--block-signal=RTMIN,RTMIN+1,RTMAX" "--list-signal-handling" "true")
                  ("--block-signal=" "--list-signal-handling" "true")
                  ("--block-signal=INVALID")
                  ("--block-signal=0")
                  ("--default-signal=EXIT")
                  ("--ignore-signal=BADSIG")))
      (check-env sg :clean-env t :label "signals"))

    ;; Also check --default-signal without arg (resets all, including HUP)
    (check-env '("--default-signal" "--list-signal-handling" "true") :clean-env t :label "default all sigs")
    (check-env '("--default-signal" "-v" "true") :clean-env t :label "default all sigs debug")

    ;; 6. -v debug trace
    (check-env '("-i" "-v" "-u" "PATH" "A=1" "-a" "my0" "-C" "/tmp" "/bin/sh" "-c" "echo ok")
               :clean-env t :label "debug trace")

    ;; 7. --env0-from and --quoting-style (coreutils git features)
    (with-temp-dir (tmpdir "env_test_")
      (let ((ef (path-join tmpdir "env0.dat"))
            (bad-ef (path-join tmpdir "bad_env0.dat")))
        (write-bytes-file ef (bytes "FOO=bar" 0 "SP=a b" 0))
        (assert-ours (list "-i" (concatenate 'string "--env0-from=" ef))
                     :expected-out (format nil "FOO=bar~%SP=a b~%")
                     :label "env0-from -i")
        (assert-ours '("-i" "--env0-from=-")
                     :stdin (bytes "X=1" 0 "Y=2" 0)
                     :expected-out (format nil "X=1~%Y=2~%")
                     :label "env0-from stdin")
        (assert-ours '("-i" "--env0-from=-")
                     :stdin (bytes "A=1" 0 "B=2" 0 "A=3" 0 "PLAIN" 0)
                     :expected-out (format nil "A=3~%B=2~%PLAIN~%")
                     :label "env0-from -i dedup")
        (check-env '("-v" "-S" "/bin/echo ${EMPTY_CHECK} foo")
                   :clean-env t :extra-env '(("EMPTY_CHECK" . ""))
                   :label "split-string empty exported")
        (assert-ours (list "-i" (concatenate 'string "--env0-from=" ef) "--quoting-style=c")
                     :expected-out (format nil "\"FOO\"=\"bar\"~%\"SP\"=\"a b\"~%")
                     :label "quoting-style=c")
        (assert-ours (list "-i" (concatenate 'string "--env0-from=" ef) "--quoting-style=shell-always")
                     :expected-out (format nil "'FOO'='bar'~%'SP'='a b'~%")
                     :label "quoting-style=shell-always")
        (assert-ours (list "-i" (concatenate 'string "--env0-from=" ef) "--quoting-style=escape")
                     :expected-out (format nil "FOO=bar~%SP=a b~%")
                     :label "quoting-style=escape")
        (assert-ours '("--quoting-style=bad")
                     :expected-rc 1
                     :label "bad quoting style")

        (write-bytes-file bad-ef "FOO=bar")
        (assert-ours (list (concatenate 'string "--env0-from=" bad-ef))
                     :expected-rc 125
                     :label "env0-from no trailing nul")
        (assert-ours '("--env0-from=/no_such_file_xyz")
                     :expected-rc 125
                     :label "env0-from missing")))

    ;; 8. PTY quoting check
    (dolist (qs-env '(nil
                      (("QUOTING_STYLE" . "literal"))
                      (("QUOTING_STYLE" . "c"))))
      (multiple-value-bind (g-out g-rc)
          (run-on-pty gnu '("-i" "A=hello world") :extra-env qs-env)
        (multiple-value-bind (o-out o-rc)
            (run-on-pty ours '("-i" "A=hello world") :extra-env qs-env)
          (check-cond (and (string= g-out o-out) (eql g-rc o-rc))
                      "pty quoting" "env=~s gnu=~s ours=~s" qs-env g-out o-out))))

    ;; 9. --help and --version
    (check-help-version ours :flags '("--help" "--he" "--version" "--ve"))
    (report-and-exit)))
