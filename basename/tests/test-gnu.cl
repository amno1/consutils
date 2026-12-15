;;; test-gnu.cl — Compare basename binary (argv[1]) with GNU basename and
;;; verify basename.api edge cases.

(require :asdf)
(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(let* ((dir (make-pathname :directory (pathname-directory *load-truename*)
                           :name nil :type nil))
       (root (truename (merge-pathnames
                        (make-pathname :directory '(:relative :up :up))
                        dir)))
       (common-dir (merge-pathnames "../conslib/" root))
       (base-dir (merge-pathnames "basename/" root)))
  (pushnew common-dir asdf:*central-registry* :test #'equal)
  (pushnew base-dir asdf:*central-registry* :test #'equal)
  (asdf:load-system "basename/api"))

(defpackage #:consutils.tests.basename-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.basename-gnu)

(defun run-on-pty (prog args &key extra-env)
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
       (ours (resolve-ours "basename" "../../bin/basename" *load-truename* (first args)))
       (gnu "/usr/bin/basename"))
  (labels ((check-basename (argv &key label)
             (check-gnu gnu ours argv
                        :canonical "basename"
                        :minimal-env t
                        :label label))
           (check-api (name pred)
             (check-cond pred name "api assertion failed")))

    ;; 1. Coreutils basename CLI parity
    (dolist (argv '(("")
                    ("/")
                    ("//")
                    ("///")
                    ("/a/b")
                    ("/a/b/")
                    ("a/b/")
                    ("d/f" "f")
                    ("f.s" ".s")
                    ("fs" "s")
                    ("fs" "fs")
                    ("fs" "x")
                    ("a" ".h")
                    ("/" "/")
                    ("///a///" "//")
                    ("-a" "a/b" "c/d/")
                    ("-s" ".h" "include/stdio.h" "a/foo.h" "b/bar")
                    ("-a" "-s" ".c" "dir/a.c" "b.c" "/")
                    ("-z" "a/b")
                    ("-z" "-a" "a/b" "c/d")
                    ("--multiple" "-s" ".txt" "x.txt" "y")
                    ("--zero" "/usr/bin/sort")
                    ("--" "-a")
                    ("--" "/a/b.h" ".h")
                    ()
                    ("a" "b" "c")
                    ("-x" "a")
                    ("--unknown" "a")
                    ("--suffix")
                    ("-a")
                    ("--help")
                    ("--version")))
      (check-basename argv :label "cli"))

    ;; 2. PTY quoting parity
    (dolist (qs-env '(nil
                      (("QUOTING_STYLE" . "literal"))
                      (("QUOTING_STYLE" . "c"))
                      (("QUOTING_STYLE" . "shell-always"))))
      (multiple-value-bind (g-out g-rc)
          (run-on-pty gnu '("dir/has space" "other/plain") :extra-env qs-env)
        (multiple-value-bind (o-out o-rc)
            (run-on-pty ours '("dir/has space" "other/plain") :extra-env qs-env)
          (check-cond (and (string= g-out o-out) (eql g-rc o-rc))
                      "pty quoting" "env=~s gnu=~s ours=~s" qs-env g-out o-out))))

    ;; 3. basename.api unit checks
    (multiple-value-bind (s e) (basename.api::basename-range "/a/b.c/" ".c")
      (check-api "basename-range" (and (= s 3) (= e 4))))
    (check-api "suffix-end"
               (and (= (basename.api::suffix-end "foo" 0 3 "foo") 3)
                    (= (basename.api::suffix-end "foo" 0 3 "oo") 1)))
    (check-api "strip-trailing-slashes-empty"
               (string= "" (basename.api:strip-trailing-slashes "")))
    (check-api "strip-suffix-nil-signals-type-error"
               (handler-case (progn (basename.api:strip-suffix "a.c" nil) nil)
                 (type-error (e) (eq (type-error-expected-type e) 'string))))
    (check-api "strip-trailing-slashes-nil-signals-type-error"
               (handler-case (progn (basename.api:strip-trailing-slashes nil) nil)
                 (type-error (e) (eq (type-error-expected-type e) 'string))))
    (check-api "basename-adjustable-string"
               (let ((adj (make-array 5 :element-type 'character :adjustable t
                                        :fill-pointer 5 :initial-contents "plain")))
                 (string= "plain" (basename.api:basename adj))))
    (check-api "output-basename-quoting-styles"
               (and (string= (format nil "\"a b\"~%")
                             (with-output-to-string (s)
                               (basename.api:output-basename "dir/a b" :quote :c :stream s)))
                    (string= (format nil "'plain'~%")
                             (with-output-to-string (s)
                               (basename.api:output-basename "dir/plain" :quote :shell-always :stream s)))
                    (string= (format nil "a b~%")
                             (with-output-to-string (s)
                               (basename.api:output-basename "dir/a b" :quote :literal :stream s)))
                    (string= (format nil "'a b'~%plain~%")
                             (with-output-to-string (s)
                               (basename.api:basename-batch '("dir/a b" "plain") :quote t :stream s)))
                    (string= (format nil "\"a b\"~C\"plain\"~C" #\Nul #\Nul)
                             (with-output-to-string (s)
                               (basename.api:basename-batch '("dir/a b" "plain")
                                                            :zero t :quote :c :stream s))))))

  (report-and-exit))
