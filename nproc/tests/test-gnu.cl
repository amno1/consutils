;;; test-gnu.cl — Compare nproc (argv[1]) with GNU /usr/bin/nproc.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.nproc-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.nproc-gnu)

(defun omp-env-keys ()
  "Return all environment variable names starting with OMP_."
  (loop for kv in (sb-ext:posix-environ)
        for eqpos = (position #\= kv)
        when (and eqpos (starts-with-p kv "OMP_"))
          collect (subseq kv 0 eqpos)))

(let* ((args (cli-positional-args))
       (ours (resolve-ours "nproc" "../../bin/nproc" *load-truename* (first args)))
       (gnu "/usr/bin/nproc")
       (unset-omp (omp-env-keys))
       (args-list '(() ("--all") ("--ignore=1") ("--ignore=2") ("--ignore=0")
                    ("--ignore" "3") ("--ignore=100") ("--ignore=99999999999999999999")
                    ("--ignore=18446744073709551615") ("--ignore=+2") ("--ignore= 2")
                    ("--ignore=") ("--ignore=x") ("--ignore=-1") ("--ignore=1.5")
                    ("--ignore=0x10") ("--ignore") ("--all" "--ignore=1")
                    ("--ignore=1" "--all") ("--ig=1") ("--al") ("--a") ("--i=1")
                    ("--h") ("--help-x") ("--foo") ("-x") ("-a") ("x")
                    ("--all" "x") ("--" "x") ("--") ("--all=1") ("--version-x") ("1" "2")))
       (envs (list nil
                   '(("OMP_NUM_THREADS" . "3"))
                   '(("OMP_NUM_THREADS" . "1"))
                   '(("OMP_NUM_THREADS" . "100"))
                   '(("OMP_NUM_THREADS" . "0"))
                   '(("OMP_NUM_THREADS" . "x"))
                   '(("OMP_NUM_THREADS" . ""))
                   '(("OMP_NUM_THREADS" . " 4 "))
                   '(("OMP_NUM_THREADS" . "8,4"))
                   '(("OMP_NUM_THREADS" . "8 , 4"))
                   '(("OMP_NUM_THREADS" . "8x"))
                   '(("OMP_NUM_THREADS" . "-3"))
                   '(("OMP_NUM_THREADS" . "+3"))
                   '(("OMP_NUM_THREADS" . "99999999999999999999999"))
                   (list (cons "OMP_NUM_THREADS" (format nil "~c5~c" #\Tab #\Tab)))
                   '(("OMP_THREAD_LIMIT" . "2"))
                   '(("OMP_THREAD_LIMIT" . "0"))
                   '(("OMP_THREAD_LIMIT" . "x"))
                   '(("OMP_THREAD_LIMIT" . "1"))
                   '(("OMP_THREAD_LIMIT" . "100"))
                   '(("OMP_NUM_THREADS" . "5") ("OMP_THREAD_LIMIT" . "3"))
                   '(("OMP_NUM_THREADS" . "2") ("OMP_THREAD_LIMIT" . "6"))
                   '(("OMP_NUM_THREADS" . "0") ("OMP_THREAD_LIMIT" . "4"))
                   '(("OMP_NUM_THREADS" . "3") ("OMP_THREAD_LIMIT" . "x")))))
  (flet ((check-nproc (argv &key extra-env wrap label)
           (check-gnu gnu ours argv
                      :canonical "nproc"
                      :strip-version nil
                      :unset-env unset-omp
                      :extra-env extra-env
                      :wrap wrap
                      :label label)))
    (dolist (e envs)
      (dolist (a args-list)
        (check-nproc a :extra-env e :label "env")))

    (if (which "taskset")
        (dolist (mask '("0" "0,1" "0-3" "1,3,5" "0-19" "19" "2-4,7"))
          (dolist (a '(() ("--all") ("--ignore=1") ("--ignore=10")))
            (dolist (e '(nil (("OMP_NUM_THREADS" . "7")) (("OMP_THREAD_LIMIT" . "2"))))
              (check-nproc a :extra-env e :wrap (list "taskset" "-c" mask) :label "affinity"))))
        (format t "(no taskset: skipping the affinity cases)~%"))

    ;; A cgroup CPU quota, through a transient systemd scope
    (when (which "systemd-run")
      (dolist (quota '("50%" "100%" "250%" "400%" "1000%"))
        (let ((wrap (list "systemd-run" "--user" "--scope" "-q" "-p"
                          (concatenate 'string "CPUQuota=" quota))))
          (multiple-value-bind (out err rc)
              (ignore-errors
                (run-prog (first wrap) (append (rest wrap) '("true")) :search t))
            (declare (ignore out err))
            (unless (eql rc 0)
              (format t "(systemd-run --user not usable here: skipping the cgroup quota cases)~%")
              (return))
            (dolist (a '(() ("--all") ("--ignore=1")))
              (dolist (e '(nil (("OMP_THREAD_LIMIT" . "2")) (("OMP_NUM_THREADS" . "9"))))
                (check-nproc a :extra-env e :wrap wrap
                             :label (concatenate 'string "quota " quota))))))))

    (check-help-version ours :flags '("--help" "--version"))
    (report-and-exit)))
