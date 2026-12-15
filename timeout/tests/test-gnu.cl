;;; test-gnu.cl — Compare timeout (argv[1]) with GNU /usr/bin/timeout.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.timeout-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.timeout-gnu)

;;; Alien helpers for pre-exec signal mask / handler tests (block SIGALRM, ignore SIGCHLD)
(sb-alien:define-alien-routine ("dup2" %dup2) sb-alien:int
  (oldfd sb-alien:int)
  (newfd sb-alien:int))

(sb-alien:define-alien-routine ("close" %close) sb-alien:int
  (fd sb-alien:int))

(sb-alien:define-alien-routine ("execve" %execve) sb-alien:int
  (path sb-alien:c-string)
  (argv (* sb-alien:c-string))
  (envp (* sb-alien:c-string)))

(sb-alien:define-alien-routine ("_exit" %exit) sb-alien:void
  (status sb-alien:int))

(sb-alien:define-alien-routine ("sigemptyset" %sigemptyset) sb-alien:int
  (set sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("sigaddset" %sigaddset) sb-alien:int
  (set sb-sys:system-area-pointer)
  (signum sb-alien:int))

(sb-alien:define-alien-routine ("sigprocmask" %sigprocmask) sb-alien:int
  (how sb-alien:int)
  (set sb-sys:system-area-pointer)
  (oldset sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("signal" %signal) sb-sys:system-area-pointer
  (signum sb-alien:int)
  (handler sb-sys:system-area-pointer))

(defconstant +sig-block+ 0)

(defun drain-fd-latin1 (fd)
  (let ((buf (make-array 4096 :element-type '(unsigned-byte 8)))
        (out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (loop
      (handler-case
          (sb-sys:with-pinned-objects (buf)
            (let ((n (sb-posix:read fd (sb-sys:vector-sap buf) (length buf))))
              (when (<= n 0)
                (return))
              (loop for i from 0 below n
                    do (vector-push-extend (aref buf i) out))))
        (sb-posix:syscall-error ()
          (return))))
    (bytes->latin1 out)))

(defun run-with-preexec (prog argv mode)
  "Run PROG with ARGV in a minimal LC_ALL=C PATH=/usr/bin:/bin env, applying
pre-exec MODE (:block-alrm or :ignore-chld) between fork and execve."
  (multiple-value-bind (out-r out-w) (sb-posix:pipe)
    (multiple-value-bind (err-r err-w) (sb-posix:pipe)
      (let* ((devnull (sb-posix:open "/dev/null" sb-posix:o-rdonly))
             (all-args (cons prog argv))
             (argc (length all-args))
             (c-argv (sb-alien:make-alien sb-alien:c-string (1+ argc)))
             (env-list (build-env :minimal-env t))
             (envc (length env-list))
             (c-envp (sb-alien:make-alien sb-alien:c-string (1+ envc))))
        (unwind-protect
             (progn
               (loop for s in all-args
                     for i from 0
                     do (setf (sb-alien:deref c-argv i) s))
               (setf (sb-alien:deref c-argv argc) nil)
               (loop for e in env-list
                     for i from 0
                     do (setf (sb-alien:deref c-envp i) e))
               (setf (sb-alien:deref c-envp envc) nil)
               (let ((pid (sb-posix:fork)))
                 (when (zerop pid)
                   (%dup2 devnull 0)
                   (%dup2 out-w 1)
                   (%dup2 err-w 2)
                   (%close devnull)
                   (%close out-r)
                   (%close out-w)
                   (%close err-r)
                   (%close err-w)
                   (ecase mode
                     (:block-alrm
                      (sb-alien:with-alien ((ss (array sb-alien:unsigned-char 128)))
                        (let ((sap (sb-alien:alien-sap ss)))
                          (%sigemptyset sap)
                          (%sigaddset sap sb-posix:sigalrm)
                          (%sigprocmask +sig-block+ sap (sb-sys:int-sap 0)))))
                     (:ignore-chld
                      (%signal sb-posix:sigchld (sb-sys:int-sap 1))))
                   (%execve prog c-argv c-envp)
                   (%exit 127))
                 ;; Parent
                 (close-fd devnull)
                 (close-fd out-w)
                 (close-fd err-w)
                 (setf devnull nil out-w nil err-w nil)
                 (let ((out (drain-fd-latin1 out-r))
                       (err (drain-fd-latin1 err-r)))
                   (multiple-value-bind (_pid status) (sb-posix:waitpid pid 0)
                     (declare (ignore _pid))
                     (let ((rc (cond
                                 ((sb-posix:wifexited status) (sb-posix:wexitstatus status))
                                 ((sb-posix:wifsignaled status) (- (sb-posix:wtermsig status)))
                                 (t status))))
                       (values (normalize-prog-output out prog "timeout" :strip-version t)
                               (normalize-prog-output err prog "timeout")
                               rc))))))
          (close-fd devnull)
          (close-fd out-r)
          (close-fd out-w)
          (close-fd err-r)
          (close-fd err-w)
          (sb-alien:free-alien c-argv)
          (sb-alien:free-alien c-envp))))))

(let* ((args (cli-positional-args))
       (ours (resolve-ours "timeout" "../../bin/timeout" *load-truename* (first args)))
       (gnu "/usr/bin/timeout"))
  (labels ((check-timeout (argv &key stdout-path label)
             (check-gnu gnu ours argv
                        :canonical "timeout"
                        :minimal-env t
                        :stdout-path stdout-path
                        :label label))
           (check-preexec (argv mode label)
             (multiple-value-bind (g-out g-err g-rc) (run-with-preexec gnu argv mode)
               (multiple-value-bind (o-out o-err o-rc) (run-with-preexec ours argv mode)
                 (if (and (string= g-out o-out) (string= g-err o-err) (eql g-rc o-rc))
                     (record-pass)
                     (progn
                       (incf *failed*)
                       (when (<= *failed* *max-fail-prints*)
                         (format t "FAIL [~a]: ~s~%" label argv)
                         (unless (string= g-out o-out)
                           (format t "  stdout gnu : ~s~%  stdout ours: ~s~%" g-out o-out))
                         (unless (string= g-err o-err)
                           (format t "  stderr gnu : ~s~%  stderr ours: ~s~%" g-err o-err))
                         (unless (eql g-rc o-rc)
                           (format t "  rc     gnu : ~s~%  rc     ours: ~s~%" g-rc o-rc))
                         (finish-output)))))))
           (run-shell-eq (script label)
             (multiple-value-bind (g-out g-err g-rc)
                 (run-prog "sh" (list "-c" (replace-all script "PROG" gnu))
                           :minimal-env t :timeout 15 :search t :canonical gnu)
               (multiple-value-bind (o-out o-err o-rc)
                   (run-prog "sh" (list "-c" (replace-all script "PROG" ours))
                             :minimal-env t :timeout 15 :search t :canonical ours)
                 (let ((g-out-n (normalize-prog-output g-out gnu "timeout"))
                       (g-err-n (normalize-prog-output g-err gnu "timeout"))
                       (o-out-n (normalize-prog-output o-out ours "timeout"))
                       (o-err-n (normalize-prog-output o-err ours "timeout")))
                   (check-cond (and (eql g-rc o-rc)
                                    (string= g-out-n o-out-n)
                                    (string= g-err-n o-err-n))
                               label
                               "gnu(rc=~a out=~s err=~s) ours(rc=~a out=~s err=~s)"
                               g-rc g-out o-err o-rc o-out o-err))))))
    ;; 1. CLI, help, version, invalid durations & signals, 125/126/127
    (dolist (argv '(()
                    ("10")
                    ("--help")
                    ("--version")
                    ("--unknown")
                    ("-x" "1" "true")
                    ("-s")
                    ("-k")
                    ("--signal")
                    ("--kill-after")
                    ("--help=foo")
                    ("invalid" "true")
                    (" -0.1" "true")
                    (" -1e-10000" "true")
                    ("42D" "true")
                    ("" "true")
                    ("NaN" "true")
                    ("--kill-after=invalid" "1" "true")
                    ("--signal=invalid" "1" "true")
                    ("-s" "255" "1" "true")
                    ("-s" "RTMIN-1" "1" "true")
                    ("-s" "RTMAX+1" "1" "true")
                    ("10" ".")
                    ("10" "/no_such_cmd_timeout_xyz")))
      (check-timeout argv :label "cli"))

    (when (probe-file "/dev/full")
      (check-timeout '("--help") :stdout-path "/dev/full" :label "dev-full-help"))

    ;; 2. Basic & parameter variations
    (dolist (argv '(("10" "true")
                    ("1d" "true")
                    ("1h" "true")
                    ("1m" "true")
                    ("1s" "true")
                    ("0" "true")
                    ("10.34" "sleep" "0")
                    ("9.999999999" "sleep" "0")
                    ("Inf" "sleep" "0")
                    ("1e100" "sleep" "0")
                    ("9223372036854775808" "sleep" "0")
                    ("2.34e+5d" "sleep" "0")
                    ("--" "-1" "sleep" "0")
                    ("10" "sh" "-c" "exit 2")
                    (".05" "sleep" "10")
                    ("1e-10000" "sleep" "10")
                    ("--preserve-status" ".05" "sleep" "10")
                    ("-p" "-s" "HUP" ".05" "sleep" "10")
                    ("-s0" "-k.05" ".05" "sleep" "10")
                    ("--foreground" "-s0" "-k.05" ".05" "sleep" "10")
                    ("-s" "300" "0" "true")
                    ("-s" "RTMIN" "0" "true")
                    ("-s" "RTMIN+1" ".05" "sleep" "10")
                    ("-s" "RTMAX-1" "-p" ".05" "sleep" "10")
                    ("-v" "-s0" "-k" ".05" ".05" "sleep" "10")
                    ("--verbose" "-s0" "-k" ".05" ".05" "sleep" "10")
                    ("-v" "-s" "RTMIN+2" "-k" ".05" ".05" "sh" "-c" "trap '' 36; sleep 10")))
      (check-timeout argv :label "run"))

    ;; 3. Pre-existing blocked SIGALRM
    (check-preexec '(".05" "sleep" "10") :block-alrm "blocked-alrm")

    ;; 4. Inherited ignored SIGCHLD
    (check-preexec '("10" "true") :ignore-chld "ignored-chld")

    ;; 5. Inherited ignored SIGPIPE & SIGPIPE handling
    (run-shell-eq "PROG -v .05 sleep 10 2>&1 | :" "sigpipe-verbose")
    (run-shell-eq "(trap '' PIPE && PROG 5 yes | :) 2>&1 | grep -c 'Broken pipe'" "sigpipe-ignored")
    (run-shell-eq "(setsid sleep .05 & exec PROG .2 sh -c 'sleep 2; echo foo')" "adopted-child")

    ;; 6. Process group / cascaded timeout & PR_SET_PDEATHSIG
    (with-temp-dir (tmpdir "timeout_test_")
      (let ((sig-file (path-join tmpdir "sig.received"))
            (run-file (path-join tmpdir "timeout.running"))
            (cmd-sh (path-join tmpdir "cmd.sh")))
        (write-bytes-file
         cmd-sh
         (format nil "#!/bin/sh~%trap 'touch ~a; exit 0' USR1~%touch ~a~%c=50~%while [ ! -e ~a ] && [ $c -gt 0 ]; do sleep 0.05; c=$((c-1)); done~%"
                 sig-file run-file sig-file))
        (sb-posix:chmod cmd-sh #o755)

        ;; Cascaded timeout: outer timeout sends ALRM to inner timeout
        (dolist (pair (list (list "gnu" gnu) (list "ours" ours)))
          (destructuring-bind (name prog) pair
            (ignore-errors (sb-posix:unlink sig-file))
            (ignore-errors (sb-posix:unlink run-file))
            (let ((proc (spawn-prog prog (list "-sALRM" "10" prog "-sUSR1" "10" cmd-sh)
                                    :minimal-env t)))
              (loop repeat 60
                    until (probe-file run-file)
                    do (sleep 0.05))
              (sb-posix:kill (sb-ext:process-pid proc) sb-posix:sigalrm)
              (let* ((rc (wait-prog proc :timeout 10))
                     (sig-ok (probe-file sig-file)))
                (check-cond (and (eql rc 124) sig-ok)
                            (format nil "cascade ~a" name)
                            "rc=~a sig_received=~a" rc (not (null sig-ok)))))))

        ;; PR_SET_PDEATHSIG when timeout itself gets SIGKILL
        (dolist (pair (list (list "gnu" gnu) (list "ours" ours)))
          (destructuring-bind (name prog) pair
            (ignore-errors (sb-posix:unlink sig-file))
            (ignore-errors (sb-posix:unlink run-file))
            (let ((proc (spawn-prog prog (list "-sUSR1" "10" cmd-sh)
                                    :minimal-env t)))
              (loop repeat 60
                    until (probe-file run-file)
                    do (sleep 0.05))
              (sb-posix:kill (sb-ext:process-pid proc) sb-posix:sigkill)
              (wait-prog proc :timeout 10)
              (let ((got (loop repeat 40
                               thereis (if (probe-file sig-file) t (progn (sleep 0.05) nil)))))
                (check-cond got
                            (format nil "pdeathsig ~a" name)
                            "sig.received not created")))))

        ;; External SIGTERM to timeout
        (dolist (pair (list (list "gnu" gnu) (list "ours" ours)))
          (destructuring-bind (name prog) pair
            (let ((proc (spawn-prog prog '("10" "sleep" "10")
                                    :minimal-env t
                                    :stdout-path "/dev/null"
                                    :stderr-path "/dev/null")))
              (sleep 0.05)
              (sb-posix:kill (sb-ext:process-pid proc) sb-posix:sigterm)
              (let ((rc (wait-prog proc :timeout 10)))
                (check-cond (or (eql rc (- sb-posix:sigterm))
                                (eql rc (+ 128 sb-posix:sigterm)))
                            (format nil "external-term ~a" name)
                            "rc=~a" rc)))))))

    (report-and-exit)))
