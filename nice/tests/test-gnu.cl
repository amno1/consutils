;;; test-gnu.cl — Compare nice (argv[1]) with GNU /usr/bin/nice.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.nice-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.nice-gnu)

(let* ((args (cli-positional-args))
       (ours (resolve-ours "nice" "../../bin/nice" *load-truename* (first args)))
       (gnu "/usr/bin/nice"))
  (flet ((check-nice (argv &key stderr-path label)
           (check-gnu gnu ours argv
                      :canonical "nice"
                      :minimal-env t
                      :stderr-path stderr-path
                      :label label)))
    ;; 1. Standard CLI & print current niceness
    (dolist (opt '(()
                   ("--help")
                   ("--version")
                   ("--unknown")
                   ("---")
                   ("-x")
                   ("-n")
                   ("--adjustment")
                   ("--adjustment=")
                   ("--help=foo")
                   ("-n" "1")
                   ("-n" "0")
                   ("-n" "1a")
                   ("-1a" "true")
                   ("-n" "1+2-3" "true")
                   ("-n" "-n" "true")))
      (check-nice opt :label "cli"))

    ;; 2. Adjustment variations from coreutils nice.sh (running /usr/bin/nice as child)
    (dolist (c '(("/usr/bin/nice")
                 ("-1" "/usr/bin/nice")
                 ("-12" "/usr/bin/nice")
                 ("-1" "-2" "/usr/bin/nice")
                 ("-n" "1" "/usr/bin/nice")
                 ("-n1" "/usr/bin/nice")
                 ("--adjustment=1" "/usr/bin/nice")
                 ("--adj" "1" "/usr/bin/nice")
                 ("-n" "1" "-2" "/usr/bin/nice")
                 ("-n" "1" "-+12" "/usr/bin/nice")
                 ("-2" "-n" "1" "/usr/bin/nice")
                 ("-2" "-n" "12" "/usr/bin/nice")
                 ("-+1" "/usr/bin/nice")
                 ("-+12" "/usr/bin/nice")
                 ("-+1" "-+12" "/usr/bin/nice")
                 ("-n" "+1" "/usr/bin/nice")
                 ("--1" "-2" "/usr/bin/nice")
                 ("--1" "-2" "-13" "/usr/bin/nice")
                 ("--1" "-n" "2" "/usr/bin/nice")
                 ("--1" "-n" "2" "-3" "/usr/bin/nice")
                 ("--1" "-n" "2" "-13" "/usr/bin/nice")
                 ("-n" "-1" "-12" "/usr/bin/nice")
                 ("--1" "-12" "/usr/bin/nice")
                 ("-n" " 5" "/usr/bin/nice")
                 ("-n" "99999999999999999999999999" "/usr/bin/nice")
                 ("--" "/bin/echo" "-n" "hi")
                 ("/bin/echo" "-n" "arg")))
      (check-nice c :label "adjust"))

    ;; 3. Negative niceness (unprivileged EPERM warning + still runs command; /dev/full stderr failure)
    (dolist (c '(("-n" "-1" "true")
                 ("--1" "true")
                 ("--adj" "-1" "true")
                 ("-n" "-99999999999999999999999999" "true")))
      (check-nice c :label "neg-nice"))

    (when (probe-file "/dev/full")
      (check-nice '("-n" "-39" "/usr/bin/nice")
                  :stderr-path "/dev/full"
                  :label "dev-full-stderr"))

    ;; 4. Exit status propagation and exec failures (126 / 127)
    (dolist (c '(("sh" "-c" "exit 2")
                 (".")
                 ("no_such_command_xyz_123")))
      (check-nice c :label "exit-status"))

    (report-and-exit)))
