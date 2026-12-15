;;; test-gnu.cl — Compare nohup (argv[1]) with GNU /usr/bin/nohup.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.nohup-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.nohup-gnu)

(defun read-nonblocking-pty (fd)
  "Set FD non-blocking and read available bytes as a latin-1 string."
  (let ((flags (sb-posix:fcntl fd sb-posix:f-getfl)))
    (sb-posix:fcntl fd sb-posix:f-setfl (logior flags sb-posix:o-nonblock)))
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

(let* ((args (cli-positional-args))
       (ours (resolve-ours "nohup" "../../bin/nohup" *load-truename* (first args)))
       (gnu "/usr/bin/nohup"))
  (flet ((norm (prog text)
           (normalize-prog-output text prog "nohup" :strip-version t))
         (check-nohup (argv &key extra-env cwd label)
           (check-gnu gnu ours argv
                      :canonical "nohup"
                      :minimal-env t
                      :extra-env (append (list (cons "HOME" (or cwd "/tmp"))) extra-env)
                      :cwd cwd
                      :label label)))
    ;; 1. CLI & option errors
    (dolist (opt '(("--help") ("--version") () ("--unknown") ("-x")))
      (check-nohup opt :label "cli")
      (check-nohup opt :extra-env '(("POSIXLY_CORRECT" . "1")) :label "cli-posixly"))

    ;; 2. Non-TTY stdout/stderr/stdin pass-through & exit status propagation
    (check-nohup '("sh" "-c" "echo stdout; echo stderr 1>&2; exit 7") :label "nontty")
    (check-nohup '("--" "echo" "--help") :label "dashdash")
    (check-nohup '("no_such_cmd_xyz") :label "enoent")

    (with-temp-dir (td "nohup_test_")
      (let ((unexec (path-join td "k")))
        (touch-file unexec #o0)
        (check-nohup (list unexec) :cwd td :label "eacces-126"))

      ;; 3. TTY stdin + pipe stdout -> "nohup: ignoring input\n" & stdin unreadable
      (let ((results
              (loop for prog in (list gnu ours)
                    collect (with-pty (m0 s0)
                              m0
                              (multiple-value-bind (out err rc)
                                  (run-prog prog '("sh" "-c" "cat 2>/dev/null; echo rc=$?; echo err 1>&2")
                                            :minimal-env t
                                            :extra-env (list (cons "HOME" td))
                                            :cwd td
                                            :stdin-fd s0
                                            :timeout 10)
                                (list out (norm prog err) rc))))))
        (check-cond (equal (first results) (second results))
                    "tty-stdin-pipe-out"
                    "gnu=~s ours=~s" (first results) (second results)))

      ;; 4. TTY stdout -> creates nohup.out with 0600 even under umask 0600, TTY stdin -> unreadable
      (dolist (pair (list (list "gnu" gnu) (list "ours" ours)))
        (destructuring-bind (tag prog) pair
          (let ((wd (path-join td (concatenate 'string "wd_" tag))))
            (sb-posix:mkdir wd #o755)
            (with-pty (m0 s0)
              m0
              (with-pty (m1 s1 tty1)
                m1 s1
                (multiple-value-bind (out err rc)
                    (with-umask #o600
                      (run-prog prog (list "echo" (concatenate 'string "hi_" tag))
                                :minimal-env t
                                :extra-env (list (cons "HOME" wd))
                                :cwd wd
                                :stdin-fd s0
                                :stdout-path tty1
                                :timeout 10))
                  (declare (ignore out))
                  (let* ((out-file (path-join wd "nohup.out"))
                         (exists (probe-file out-file)))
                    (check-cond (and (eql rc 0) exists)
                                (format nil "~a-tty-stdout-rc" tag)
                                "rc=~a exists=~a err=~s" rc exists err)
                    (check-cond (and exists
                                     (string= (bytes->latin1 (read-bytes-file out-file))
                                              (format nil "hi_~a~%" tag)))
                                (format nil "~a-nohup-out-content" tag))
                    (check-cond (and exists
                                     (eql (logand (sb-posix:stat-mode (sb-posix:stat out-file)) #o777)
                                          #o600))
                                (format nil "~a-nohup-out-mode" tag))
                    (check-cond (string= (norm prog err)
                                         (format nil "nohup: ignoring input and appending output to 'nohup.out'~%"))
                                (format nil "~a-tty-err" tag)
                                "~s" err))))))))

      ;; 5. Read-only cwd fallback to $HOME/nohup.out
      (let ((ro (path-join td "ro")))
        (sb-posix:mkdir ro #o755)
        (sb-posix:chmod ro #o555)
        (unwind-protect
             (dolist (pair (list (list "gnu" gnu) (list "ours" ours)))
               (destructuring-bind (tag prog) pair
                 (let ((hm (path-join td (concatenate 'string "home_" tag))))
                   (sb-posix:mkdir hm #o755)
                   (with-pty (m1 s1 tty1)
                     m1 s1
                     (multiple-value-bind (out err rc)
                         (run-prog prog '("echo" "in_home")
                                   :minimal-env t
                                   :extra-env (list (cons "HOME" hm))
                                   :cwd ro
                                   :stdout-path tty1
                                   :timeout 10)
                       (declare (ignore out))
                       (let* ((hf (path-join hm "nohup.out"))
                              (exists (probe-file hf)))
                         (check-cond (and (eql rc 0)
                                          exists
                                          (string= (bytes->latin1 (read-bytes-file hf))
                                                   (format nil "in_home~%")))
                                     (format nil "~a-home-fallback" tag)
                                     "rc=~a err=~s" rc err)))))))
          (sb-posix:chmod ro #o755)))

      ;; 6. TTY stdout + 2>/dev/full -> 125 & empty nohup.out
      (when (probe-file "/dev/full")
        (dolist (pair (list (list "gnu" gnu) (list "ours" ours)))
          (destructuring-bind (tag prog) pair
            (let ((wd (path-join td (concatenate 'string "full_" tag))))
              (sb-posix:mkdir wd #o755)
              (with-pty (m1 s1 tty1)
                m1 s1
                (multiple-value-bind (out err rc)
                    (run-prog prog '("echo" "hi")
                              :minimal-env t
                              :extra-env (list (cons "HOME" wd))
                              :cwd wd
                              :stdout-path tty1
                              :stderr-path "/dev/full"
                              :timeout 10)
                  (declare (ignore out err))
                  (check-cond (eql rc 125)
                              (format nil "~a-dev-full-rc" tag)
                              "rc=~a" rc)
                  (let ((nf (path-join wd "nohup.out")))
                    (check-cond (and (probe-file nf)
                                     (zerop (length (read-bytes-file nf))))
                                (format nil "~a-dev-full-empty-out" tag)))))))))

      ;; 7. TTY stderr + pipe stdout -> "redirecting standard error to standard output" & stderr merged
      (let ((results
              (loop for prog in (list gnu ours)
                    collect (with-pty (m2 s2 tty2)
                              s2
                              (multiple-value-bind (out err rc)
                                  (run-prog prog '("sh" "-c" "echo out; echo err 1>&2")
                                            :minimal-env t
                                            :extra-env (list (cons "HOME" td))
                                            :cwd td
                                            :stderr-path tty2
                                            :timeout 10)
                                (declare (ignore err))
                                (let ((tty-msg (read-nonblocking-pty m2)))
                                  (list out (norm prog tty-msg) rc)))))))
        (check-cond (equal (first results) (second results))
                    "tty-stderr-redirect"
                    "gnu=~s ours=~s" (first results) (second results)))

      ;; 8. Verify SIGHUP is ignored (bit 0 in SigIgn of /proc/self/status) in child
      (multiple-value-bind (out err rc)
          (run-prog ours '("awk" "/^SigIgn:/{print $2}" "/proc/self/status") :timeout 10)
        (declare (ignore err rc))
        (let* ((trimmed (string-trim '(#\Space #\Newline #\Return #\Tab) out))
               (sigign (ignore-errors (parse-integer trimmed :radix 16))))
          (check-cond (and sigign (= (logand sigign 1) 1))
                      "sighup-ignored"
                      "SigIgn=~a" trimmed)))

      ;; 9. Failed execvp with TTY stderr restores original tty stderr and writes diagnostic
      (let ((results
              (loop for prog in (list gnu ours)
                    for bname = (subseq prog (1+ (or (position #\/ prog :from-end t) -1)))
                    for wd = (path-join td (concatenate 'string "fail_exec_" bname))
                    do (ignore-errors (sb-posix:mkdir wd #o755))
                    collect (with-pty (m1 s1 tty1)
                              m1 s1
                              (with-pty (m2 s2 tty2)
                                s2
                                (multiple-value-bind (out err rc)
                                    (run-prog prog '("no_such_cmd_xyz")
                                              :minimal-env t
                                              :extra-env (list (cons "HOME" wd))
                                              :cwd wd
                                              :stdout-path tty1
                                              :stderr-path tty2
                                              :timeout 10)
                                  (declare (ignore out err))
                                  (let ((tty-err (read-nonblocking-pty m2)))
                                    (list (norm prog tty-err) rc))))))))
        (check-cond (and (equal (first results) (second results))
                         (eql (second (second results)) 127))
                    "tty-stderr-exec-fail"
                    "gnu=~s ours=~s" (first results) (second results))))

    (report-and-exit)))
