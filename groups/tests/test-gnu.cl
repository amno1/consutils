;;; test-gnu.cl — Compare groups (argv[1]) with GNU /usr/bin/groups.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.groups-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.groups-gnu)

(let* ((args (cli-positional-args))
       (ours (resolve-ours "groups" "../../bin/groups" *load-truename* (first args)))
       (gnu "/usr/bin/groups")
       (users (list "root" "daemon" "nobody" (or (sb-ext:posix-getenv "USER") "root")
                    "0" "1" "65534" (format nil "~d" (sb-posix:getuid))
                    "nosuchuser" "99999" "" " " "+0" "-1" "-"
                    "root:root" "a b" "a'b" "a\\b"
                    (format nil "a~cb" #\Tab)
                    (format nil "a~cb" (code-char 1))
                    "Root")))
  (flet ((check-groups (argv &key extra-env wrap label)
           (check-gnu gnu ours argv
                      :canonical "groups"
                      :extra-env extra-env
                      :wrap wrap
                      :label label)))
    ;; Current process and single users
    (check-groups nil :label "no args")
    (dolist (u users)
      (check-groups (list u) :label "single user"))

    ;; Multiple users
    (dolist (m '(("root" "daemon")
                 ("root" "nobody" "daemon")
                 ("root" "nosuchuser" "daemon")
                 ("nosuchuser1" "nosuchuser2")
                 ("0" "root" "")))
      (check-groups m :label "multi users"))

    ;; Options and error handling
    (dolist (o '(("-x") ("-g") ("-G") ("-n") ("-r") ("-z")
                 ("--foo") ("--help=1") ("--version=1")
                 ("--") ("--" "root") ("--" "-x") ("--" "--help")
                 ("root" "--") ("root" "-x")))
      (check-groups o :label "opts"))

    ;; Permuted vs POSIXLY_CORRECT
    (dolist (argv '(("root" "--help") ("root" "--version") ("root" "--he") ("root" "-x")))
      (check-groups argv :label "permuted")
      (check-groups argv :extra-env '(("POSIXLY_CORRECT" . "1")) :label "POSIXLY_CORRECT"))

    ;; Help and version outputs
    (check-help-version ours :flags '("--help" "--he" "--version" "--ve"))

    ;; User namespaces
    (if (unsharep '("-r" "true"))
        (dolist (wrap '(("unshare" "-r") ("unshare" "-U")))
          (when (unsharep (append (rest wrap) '("true")))
            (check-groups nil :wrap wrap :label "namespace current")
            (check-groups '("root") :wrap wrap :label "namespace root")
            (check-groups '("root" "nosuchuser") :wrap wrap :label "namespace multi")))
        (format t "(no user namespaces here: skipping unshare cases)~%"))

    (report-and-exit)))
