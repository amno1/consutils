;;; test-gnu.cl — Compare the readlink program (argv[1]) with GNU readlink.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.readlink-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.readlink-gnu)

(defun run-on-pty (prog args &key extra-env cwd)
  (multiple-value-bind (master slave) (open-pty)
    (let ((s-stream nil)
          (proc nil)
          (env-list (build-env :extra-env extra-env :locale "C")))
      (unwind-protect
           (progn
             (setf s-stream (sb-sys:make-fd-stream slave :output t :auto-close t
                                                   :external-format :latin-1))
             (setf slave nil)
             (setf proc (sb-ext:run-program prog args
                                            :environment env-list
                                            :directory cwd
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
       (ours (resolve-ours "readlink" "../../bin/readlink" *load-truename* (first args)))
       (gnu "/usr/bin/readlink"))
  (flet ((check-rl (argv &key extra-env cwd label)
           (check-gnu gnu ours argv
                      :canonical "readlink"
                      :extra-env extra-env
                      :cwd cwd
                      :locale "C"
                      :strip-version nil
                      :label label)))

    ;; 1. Basic CLI options and errors
    (check-rl '() :label "missing operand")
    (check-rl '("-x") :label "invalid short option")
    (check-rl '("-xyz") :label "invalid clustered option")
    (check-rl '("--foo") :label "unrecognized option")
    (check-rl '("--canon") :label "ambiguous option")
    (check-rl '("--canonicalize=foo") :label "unexpected argument")
    (check-rl '("--zero=yes") :label "unexpected argument")
    (check-rl '("--no-newline=1") :label "unexpected argument")

    ;; Help and version
    (multiple-value-bind (h-out h-err h-rc) (run-prog ours '("--help"))
      (declare (ignore h-err))
      (check-cond (and (eql h-rc 0)
                       (search "Usage:" h-out)
                       (search "--canonicalize" h-out))
                  "--help" "--help output mismatch: rc=~a" h-rc))
    (multiple-value-bind (v-out v-err v-rc) (run-prog ours '("--version"))
      (declare (ignore v-err))
      (check-cond (and (eql v-rc 0)
                       (search "readlink" v-out)
                       (search "License GPL" v-out))
                  "--version" "--version output mismatch: rc=~a" v-rc))

    ;; 2. Filesystem scenarios in a temp directory
    (with-temp-dir (tmpdir "rl_test_")
      (let ((reg (path-join tmpdir "regfile"))
            (subdir (path-join tmpdir "subdir"))
            (space-file (path-join tmpdir "space file")))
        (write-bytes-file reg (format nil "content~%"))
        (sb-posix:mkdir subdir #o755)
        (write-bytes-file (path-join subdir "subfile") (format nil "subcontent~%"))
        (sb-posix:symlink "regfile" (path-join tmpdir "link1"))
        (sb-posix:symlink "subdir" (path-join tmpdir "link_sub"))
        (sb-posix:symlink reg (path-join tmpdir "link_abs"))
        (sb-posix:symlink "link1" (path-join tmpdir "link_chain"))
        (sb-posix:symlink "../regfile" (path-join subdir "link_up"))
        (sb-posix:symlink "nonexistent_target" (path-join tmpdir "dangling"))
        (sb-posix:symlink "subdir/nonexistent" (path-join tmpdir "dangling_sub"))
        (sb-posix:symlink "loop" (path-join tmpdir "loop"))
        (sb-posix:symlink "loop_b" (path-join tmpdir "loop_a"))
        (sb-posix:symlink "loop_a" (path-join tmpdir "loop_b"))
        (write-bytes-file space-file (format nil "space~%"))
        (sb-posix:symlink "space file" (path-join tmpdir "link space"))

        (let ((targets '("regfile" "subdir" "link1" "link_sub" "link_abs" "link_chain"
                         "dangling" "dangling_sub" "loop" "loop_a" "nonexistent"
                         "space file" "link space" "regfile/" "subdir/" "dangling/"
                         ;; Names under what is no directory, or in a loop
                         "regfile/x" "regfile/x/y/.." "loop/x" "loop_a/x/y"
                         "nonexistent/" "subdir/../regfile" "./link1" "." ".." "/" "///"))
              (flags '(() ("-f") ("-e") ("-m") ("-n") ("-z") ("-v") ("-q") ("-s")
                       ("-fn") ("-fz") ("-fv") ("-en") ("-ez") ("-ev") ("-mn") ("-mz") ("-mv")
                       ("-vn") ("-vz") ("-qn") ("-qv") ("-vq")
                       ("--canonicalize") ("--canonicalize-existing") ("--canonicalize-missing")
                       ("--no-newline") ("--zero") ("--verbose") ("--quiet") ("--silent"))))
          (dolist (tgt targets)
            (dolist (fl flags)
              (check-rl (append fl (list tgt)) :cwd tmpdir
                        :label (format nil "target ~a" tgt)))))

        ;; Multiple operands
        (let ((multi-sets '(("link1" "link_sub")
                            ("link1" "nonexistent")
                            ("nonexistent" "link1")
                            ("link1" "link_sub" "link_abs")
                            ("link1" "dangling" "loop" "subdir")))
              (multi-flags '(() ("-f") ("-e") ("-m") ("-n") ("-z") ("-v")
                             ("-fn") ("-fz") ("-vn"))))
          (dolist (ms multi-sets)
            (dolist (mf multi-flags)
              (check-rl (append mf ms) :cwd tmpdir
                        :label (format nil "multi ~s" ms)))))

        (check-rl '("--bogus=1") :cwd tmpdir :label "unknown with value")
        (check-rl '("-s" "-n" "link1" "link1") :cwd tmpdir
                  :label "quiet -n warning")

        ;; Permuted options
        (check-rl '("link1" "-f") :cwd tmpdir :label "permuted -f")
        (check-rl '("link1" "-n") :cwd tmpdir :label "permuted -n")
        (check-rl '("link1" "link_sub" "-z") :cwd tmpdir :label "permuted -z")
        (check-rl '("--" "-f") :cwd tmpdir :label "dashdash operand")

        ;; POSIXLY_CORRECT tests
        (let ((posix-env '(("POSIXLY_CORRECT" . "1"))))
          (dolist (tgt '("regfile" "link1" "nonexistent" "subdir"))
            (check-rl (list tgt) :extra-env posix-env :cwd tmpdir :label (format nil "posixly ~a" tgt))
            (check-rl (list "-f" tgt) :extra-env posix-env :cwd tmpdir :label (format nil "posixly -f ~a" tgt))
            (check-rl (list "-e" tgt) :extra-env posix-env :cwd tmpdir :label (format nil "posixly -e ~a" tgt))
            (check-rl (list "-m" tgt) :extra-env posix-env :cwd tmpdir :label (format nil "posixly -m ~a" tgt))
            (check-rl (list "-q" tgt) :extra-env posix-env :cwd tmpdir :label (format nil "posixly -q ~a" tgt))
            (check-rl (list "-s" tgt) :extra-env posix-env :cwd tmpdir :label (format nil "posixly -s ~a" tgt))))

        ;; Quoting styles in redirected output
        (dolist (qs '("literal" "shell" "shell-always" "shell-escape" "c" "escape" "invalid"))
          (check-rl '("link space") :extra-env (list (cons "QUOTING_STYLE" qs))
                    :cwd tmpdir :label (format nil "redirected qs=~a" qs))
          (check-rl '("-z" "link space") :extra-env (list (cons "QUOTING_STYLE" qs))
                    :cwd tmpdir :label (format nil "zero qs=~a" qs)))))

    ;; 3. Terminal output (pty) testing
    (with-temp-dir (tmp-pty-dir "rl_pty_")
      (let ((link-name (path-join tmp-pty-dir "link_pty")))
        (sb-posix:symlink "target with spaces and 'quotes'" link-name)
        (dolist (qs-env '(nil
                          (("QUOTING_STYLE" . "literal"))
                          (("QUOTING_STYLE" . "shell-always"))
                          (("QUOTING_STYLE" . "c"))))
          (multiple-value-bind (g-out g-rc)
              (run-on-pty gnu (list link-name) :extra-env qs-env)
            (multiple-value-bind (o-out o-rc)
                (run-on-pty ours (list link-name) :extra-env qs-env)
              (check-cond (and (string= g-out o-out) (eql g-rc o-rc))
                          "pty quoting" "env=~s gnu=~s ours=~s" qs-env g-out o-out))))))

    (report-and-exit)))
