;;; test-gnu.cl — Compare id (argv[1]) with GNU /usr/bin/id.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.id-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.id-gnu)

(let* ((args (cli-positional-args))
       (ours (resolve-ours "id" "../../bin/id" *load-truename* (first args)))
       (gnu "/usr/bin/id")
       (users (list "root" "daemon" "nobody" "mail" (or (sb-ext:posix-getenv "USER") "root")
                    "0" "1" "8" "65534" (format nil "~d" (sb-posix:getuid))
                    " 0" (format nil "~c0" #\Tab)
                    "nosuchuser" "99999" "" " " "+0" "-1"
                    "root:root" "root:0" "root:" "root:nosuchgroup"
                    "1000:1000" ":" "a b" "Root"))
       (flags '(() ("-a") ("-u") ("-g") ("-G") ("-n") ("-r") ("-z")
                ("-un") ("-gn") ("-Gn") ("-ur") ("-gr") ("-Gr")
                ("-unr") ("-gnr") ("-Gnr") ("-uz") ("-gz") ("-Gz") ("-Gnz")
                ("-ug") ("-uG") ("-gG") ("-nr") ("-nz")
                ("-Z") ("-uZ") ("--user") ("--group") ("--groups")
                ("--name" "--user") ("--real" "--group")
                ("--zero" "--groups") ("--context") ("--us") ("--gr") ("--g")
                ("--na" "-u") ("--help-x") ("-x") ("--foo") ("--foo=bar") ("--user=1")
                ("--") ("--" "-u") ("-u" "--" "root"))))
  (flet ((check-id (argv &key wrap label)
           (check-gnu gnu ours argv
                      :canonical "id"
                      :strip-version nil
                      :wrap wrap
                      :label label)))
    (dolist (f flags)
      (check-id f :label "flags")
      (dolist (u users)
        (check-id (append f (list u)) :label "user"))
      (check-id (append f '("root" "daemon")) :label "two users")
      (check-id (append f '("root" "nosuchuser" "0")) :label "three users")
      (check-id (cons "root" f) :label "permuted"))

    (dolist (fl '(("-G") ("-Gn") ("-Gz") ("-Gnz")))
      (check-id (append fl '("root" "daemon" "nobody")) :label "multi G"))

    (check-help-version ours :flags '("--help" "--version"))

    ;; Different real/effective ids and supplementary groups: a user namespace
    (if (unsharep '("-r" "true"))
        (dolist (wrap '(("unshare" "-r")
                        ("unshare" "-U")
                        ("unshare" "-r" "setpriv" "--groups" "0,1,2")))
          (multiple-value-bind (out err rc)
              (ignore-errors
                (run-prog (first wrap) (append (rest wrap) '("true")) :search t))
            (declare (ignore out err))
            (when (eql rc 0)
              (dolist (f '(() ("-G") ("-Gn") ("-g") ("-u") ("-un") ("-gn") ("-gr") ("-ur")))
                (check-id f :wrap wrap :label "namespace")
                (check-id (append f '("root")) :wrap wrap :label "namespace+user")))))
        (format t "(no user namespaces here: skipping the unshare cases)~%"))

    (report-and-exit)))
