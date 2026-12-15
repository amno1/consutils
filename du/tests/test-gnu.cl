;;; test-gnu.cl — Compare the du program (argv[1]) with GNU du.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.du-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.du-gnu)

(sb-alien:define-alien-type timespec
  (sb-alien:struct timespec
    (tv-sec sb-alien:long)
    (tv-nsec sb-alien:long)))

(sb-alien:define-alien-routine ("utimensat" %utimensat) sb-alien:int
  (dirfd sb-alien:int)
  (pathname sb-alien:c-string)
  (times (* timespec))
  (flags sb-alien:int))

(defun set-file-times-ns (path atime-sec atime-nsec mtime-sec mtime-nsec)
  (sb-alien:with-alien ((ts (sb-alien:array timespec 2)))
    (setf (sb-alien:slot (sb-alien:deref ts 0) 'tv-sec) atime-sec
          (sb-alien:slot (sb-alien:deref ts 0) 'tv-nsec) atime-nsec
          (sb-alien:slot (sb-alien:deref ts 1) 'tv-sec) mtime-sec
          (sb-alien:slot (sb-alien:deref ts 1) 'tv-nsec) mtime-nsec)
    (let ((rc (%utimensat -100 path (sb-alien:cast ts (* timespec)) 0)))
      (unless (zerop rc)
        (error "utimensat failed for ~a (rc=~d)" path rc)))))

(defun sort-lines-transform (out err rc which-prog)
  (declare (ignore which-prog))
  (values (format nil "~{~a~^~%~}" (sort (split-lines out) #'string<))
          err rc))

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
       (ours (resolve-ours "du" "../../bin/du" *load-truename* (first args)))
       (gnu "/usr/bin/du"))
  (flet ((check-du (argv &key extra-env cwd stdin label sort-lines)
           (check-gnu gnu ours argv
                      :canonical "du"
                      :extra-env (append '(("TZ" . "UTC0")) extra-env)
                      :cwd cwd
                      :stdin stdin
                      :label label
                      :transform-fn (when sort-lines #'sort-lines-transform))))
    (with-temp-dir (tmpdir "du_test_")
      (let* ((sub1 (path-join tmpdir "sub1"))
             (sub2 (path-join tmpdir "sub2"))
             (deep (path-join sub1 "deep"))
             (f1 (path-join tmpdir "file1.txt"))
             (f2 (path-join sub1 "file2.bin"))
             (f3 (path-join deep "file3.txt"))
             (f2-hard (path-join sub2 "file2_hard.bin"))
             (link-sub1 (path-join tmpdir "link_sub1"))
             (dangling (path-join tmpdir "dangling")))
        (sb-posix:mkdir sub1 #o755)
        (sb-posix:mkdir deep #o755)
        (sb-posix:mkdir sub2 #o755)

        (write-bytes-file f1 (make-string 5000 :initial-element #\a))
        (write-bytes-file f2 (make-string 12345 :initial-element #\b))
        (write-bytes-file f3 (make-string 4096 :initial-element #\c))

        (sb-posix:link f2 f2-hard)
        (sb-posix:symlink "sub1" link-sub1)
        (sb-posix:symlink "no_such_target" dangling)

        (dolist (p (list f1 f2 f3 sub1 sub2 deep tmpdir))
          (set-file-times-ns p 1700000000 0 1700000000 123456789))

        ;; 1. Size & block formatting tests
        (dolist (opts '(() ("-s") ("-a") ("-b") ("-A") ("-h") ("--si") ("-k") ("-m")
                        ("-c") ("-s" "-c") ("-a" "-b") ("-a" "-h") ("-a" "--si")
                        ("-B512") ("-B1K") ("-B1KB") ("-B1KiB") ("-Bhuman-readable") ("-Bsi")
                        ("-S") ("-S" "-b") ("-d0") ("-d1") ("-d2") ("-s" "-d0")
                        ("-l") ("-a" "-l") ("-l" "-b") ("-a" "-b" "-l")
                        ("--inodes") ("--inodes" "-a") ("--inodes" "-s") ("--inodes" "-b")
                        ("-0" "-s") ("-t" "5000" "-a" "-b") ("-t" "-6000" "-a" "-b")
                        ("-H" "link_sub1") ("-D" "link_sub1") ("-L" "-a" "link_sub1") ("-P" "link_sub1")
                        ("-x")))
          (let ((target (if (member "link_sub1" opts :test #'string=) nil '("."))))
            (check-du (append opts target) :cwd tmpdir :sort-lines t :label "tree")))

        ;; POSIXLY_CORRECT default 512-byte blocks
        (check-du '("-s" "file1.txt")
                  :extra-env '(("POSIXLY_CORRECT" . "1"))
                  :cwd tmpdir
                  :label "posix 512")

        ;; Locale thousands grouping & decimal point
        (check-du '("-B" "'1" "-b" "-s" ".")
                  :extra-env '(("LC_ALL" . "en_US.utf8"))
                  :cwd tmpdir
                  :label "grouping en_US")
        (check-du '("-A" "-h" "-s" ".")
                  :extra-env '(("LC_ALL" . "sv_SE.utf8"))
                  :cwd tmpdir
                  :label "decimal sv_SE")

        ;; 2. Exclude & exclude-from
        (let ((excl-file (path-join tmpdir "excl.txt")))
          (write-bytes-file excl-file (format nil "*.txt~%sub2~%"))
          (check-du '("-a" "-b" "--exclude=*.txt" ".") :cwd tmpdir :sort-lines t :label "--exclude")
          (check-du '("-a" "-b" "--exclude=sub1/deep" ".") :cwd tmpdir :sort-lines t :label "--exclude path")
          (check-du '("-b" "--exclude=" ".") :cwd tmpdir :sort-lines t :label "--exclude empty")
          (check-du '("-b" "--exclude=" "./") :cwd tmpdir :label "--exclude empty slash")
          (check-du (list "-a" "-b" "-X" excl-file ".") :cwd tmpdir :sort-lines t :label "-X"))

        ;; 3. --time & --time-style
        (dolist (topts '(("--time" "-b" "file1.txt")
                         ("--time=mtime" "-b" "file1.txt")
                         ("--time=ctime" "-b" "file1.txt")
                         ("--time" "--time-style=full-iso" "-b" "file1.txt")
                         ("--time" "--time-style=long-iso" "-b" "file1.txt")
                         ("--time" "--time-style=iso" "-b" "file1.txt")
                         ("--time" "--time-style=+%Y/%m/%d" "-b" "file1.txt")))
          (check-du topts :cwd tmpdir :label "time"))

        ;; 4. --files0-from
        (let ((f0 (path-join tmpdir "files0.dat"))
              (f0-unterm (path-join tmpdir "files0-unterm.dat")))
          (write-bytes-file f0 (bytes "file1.txt" 0 "sub1/file2.bin" 0))
          (write-bytes-file f0-unterm "file1.txt")
          (check-du (list "-b" "-c" (concatenate 'string "--files0-from=" f0))
                    :cwd tmpdir :label "files0 file")
          (check-du (list "-b" (concatenate 'string "--files0-from=" f0-unterm))
                    :cwd tmpdir :label "files0 unterminated")
          (check-du '("-b" "-c" "--files0-from=-")
                    :cwd tmpdir
                    :stdin (bytes "file1.txt" 0 "sub1/file2.bin" 0)
                    :label "files0 stdin")
          (check-du '("--files0-from=-")
                    :cwd tmpdir
                    :stdin (bytes "-" 0)
                    :label "files0 dash")
          (check-du '("--files0-from=-")
                    :cwd tmpdir
                    :stdin (bytes 0 "file1.txt" 0)
                    :label "files0 empty")
          (check-du (list "-b" (concatenate 'string "--files0-from=" f0) "file1.txt")
                    :cwd tmpdir :label "files0 + arg"))

        ;; 5. Error cases & diagnostics
        (let ((noperm (path-join tmpdir "noperm")))
          (sb-posix:mkdir noperm #o755)
          (write-bytes-file (path-join noperm "secret") "x")
          (sb-posix:chmod noperm #o000)
          (unwind-protect
               (check-du '("noperm") :cwd tmpdir :label "noperm dir")
            (ignore-errors (sb-posix:chmod noperm #o755))))

        (dolist (err-case '(("missing_file")
                            ("")
                            ("-L" "dangling")
                            ("-H" "dangling")
                            ("-s" "-a")
                            ("-s" "-d" "1")
                            ("-B" "invalid")
                            ("-B" "0")
                            ("-t" "-0")
                            ("-d" "-1")
                            ("-X" "no_such_excl_file")
                            ("--foo")
                            ("-Q")))
          (check-du err-case :cwd tmpdir :label "errors"))

        ;; 6. Symlink cycle detection with -L
        (let ((cyc-dir (path-join tmpdir "cyc")))
          (sb-posix:mkdir cyc-dir #o755)
          (sb-posix:symlink ".." (path-join cyc-dir "up"))
          (check-du '("-L" "cyc") :cwd tmpdir :label "cycle -L"))

        ;; 7. Terminal quoting on PTY
        (write-bytes-file (path-join tmpdir "has space")
                          (make-string 100 :initial-element #\x))
        (dolist (qs-env '(nil
                          (("QUOTING_STYLE" . "literal"))
                          (("QUOTING_STYLE" . "c"))))
          (multiple-value-bind (g-out g-rc)
              (run-on-pty gnu '("-b" "has space") :extra-env qs-env :cwd tmpdir)
            (multiple-value-bind (o-out o-rc)
                (run-on-pty ours '("-b" "has space") :extra-env qs-env :cwd tmpdir)
              (check-cond (and (string= g-out o-out) (eql g-rc o-rc))
                          "pty quoting" "env=~s gnu=~s ours=~s" qs-env g-out o-out))))

        ;; 8. --help and --version
        (check-help-version ours))))
  (report-and-exit))
