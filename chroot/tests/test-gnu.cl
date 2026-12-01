;;; test-gnu.cl — Compare chroot (argv[1]) with GNU /usr/bin/chroot.

(load (merge-pathnames "../../tests/common/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.chroot-gnu
  (:use #:cl #:consutils.gnu-test))

(in-package #:consutils.tests.chroot-gnu)

(let* ((args (cli-positional-args))
       (ours (resolve-ours "chroot" "../../bin/chroot" *load-truename* (first args)))
       (gnu "/usr/bin/chroot"))
  (flet ((check-chroot (argv &key wrap cwd label)
           (check-gnu gnu ours argv
                      :canonical "chroot"
                      :wrap wrap
                      :cwd cwd
                      :label label)))
    (dolist (c '(()
                 ("-x")
                 ("--foo")
                 ("--groups")
                 ("--userspec")
                 ("--skip-chdir=1")
                 ("--help=1")
                 ("--version=1")
                 ("--skip-chdir" "/tmp" "true")
                 ("/nonexistent_dir_xyz" "true")
                 ("/" "true")))
      (check-chroot c :label "basic"))

    (check-help-version ours :flags '("--help" "--he" "--version" "--ve"))

    (if (unshare-p '("-r" "true"))
        (let ((wrap '("unshare" "-r")))
          (dolist (c '(("/" "echo" "hello" "world")
                       ("/" "/bin/sh" "-c" "exit 42")
                       ("/" "echo" "--help")
                       ("/" "-x")
                       ("--" "/" "echo" "ok")
                       ("--skip-chdir" "/" "pwd")
                       ("--skip-chdir" "/." "pwd")
                       ("/" "/nonexistent_cmd_xyz")
                       ("/" "/etc")
                       ("--userspec=:0" "/" "id")
                       ("--userspec=:0" "/" "echo" "ok")
                       ("--userspec=0:0" "/" "id")
                       ("--userspec=0" "/" "id")
                       ("--userspec=+0:+0" "/" "id")
                       ("--userspec=nosuchuser" "/" "true")
                       ("--userspec=root:nosuchgrp" "/" "true")
                       ("--userspec=:nosuchgrp" "/" "true")
                       ("--userspec=99999" "/" "true")
                       ("--userspec=99999:99999" "/" "true")
                       ("--groups=nosuchgrp" "/" "true")
                       ("--groups=," "/" "true")
                       ("--groups=" "/" "true")
                       ("--groups=0,99999" "/" "true")))
            (check-chroot c :wrap wrap :label "ns"))
          (check-chroot '("/" "pwd") :wrap wrap :cwd "/tmp" :label "ns chdir /"))
        (format t "(no user namespaces here: skipping unshare cases)~%"))

    (report-and-exit)))
