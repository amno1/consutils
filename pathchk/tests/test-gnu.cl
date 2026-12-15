;;; test-gnu.cl — Compare pathchk (argv[1]) with GNU /usr/bin/pathchk.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.pathchk-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.pathchk-gnu)

(defun repeat-str (str count)
  (with-output-to-string (out)
    (dotimes (i count)
      (write-string str out))))

(let* ((sb-impl::*default-external-format* :latin-1)
       (args (cli-positional-args))
       (ours (resolve-ours "pathchk" "../../bin/pathchk" *load-truename* (first args)))
       (gnu "/usr/bin/pathchk"))
  (flet ((check-pathchk (argv &key cwd (locale "C") label)
           (check-gnu gnu ours argv
                      :canonical "pathchk"
                      :minimal-env t
                      :locale locale
                      :cwd cwd
                      :label label)))
    ;; 1. CLI & option errors
    (dolist (opt '(() ("--help") ("--version") ("--unknown") ("-x") ("--portability=1")))
      (check-pathchk opt :label "cli"))

    ;; 2. Coreutils pathchk.sh + portability checks
    (with-temp-dir (td "pathchk_test_")
      (touch-file (path-join td "file"))
      (let ((no-perm (path-join td "noperm")))
        (sb-posix:mkdir no-perm #o755)
        (sb-posix:chmod no-perm 0)
        (unwind-protect
             (let ((cases (list (list "file")
                                (list "nonexistent_file")
                                (list "file/x")
                                (list (path-join no-perm "x"))
                                (list "")
                                (list "-p" "")
                                (list "-P" "")
                                (list "-p" "-P" "")
                                (list "--portability" "")
                                (list "-P" "--" "-")
                                (list "-p" "-P" "x/-")
                                (list "-P" "a/-b/c")
                                (list "-P" "--" "-a" "good")
                                (list "--portability" "A_z.0-9/sub_1")
                                (list "-p" "a@b")
                                (list "-p" "a b")
                                (list "-p" "a:b")
                                (list "-p" (bytes->latin1 (bytes "a" #xc3 #xa9 "b")))
                                (list "-p" (bytes->latin1 (bytes "a" #xce #xf0 "b")))
                                (list "-p" (make-string 255 :initial-element #\a))
                                (list "-p" (make-string 256 :initial-element #\a))
                                (list "-p" (concatenate 'string
                                                        (make-string 14 :initial-element #\a)
                                                        "/"
                                                        (make-string 14 :initial-element #\b)))
                                (list "-p" (concatenate 'string
                                                        (make-string 14 :initial-element #\a)
                                                        "/"
                                                        (make-string 15 :initial-element #\b)))
                                (list (make-string 255 :initial-element #\a))
                                (list (make-string 256 :initial-element #\a))
                                (list (concatenate 'string "nonexistent/"
                                                   (make-string 256 :initial-element #\b)))
                                (list (repeat-str "/sub" 1200))
                                (list "a" "b/c" "-P")
                                (list "--" "-P")
                                (list "file/x" "valid_second" "file/y"))))
               (dolist (c cases)
                 (check-pathchk c :cwd td :label "pathchk")))
          (ignore-errors (sb-posix:chmod no-perm #o755)))))

    (report-and-exit)))
