;;; test-gnu.cl — Compare stat (argv[1]) with GNU /usr/bin/stat.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.stat-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.stat-gnu)

(sb-alien:define-alien-type %timespec
  (sb-alien:struct %timespec
    (tv-sec sb-alien:long)
    (tv-nsec sb-alien:long)))

(sb-alien:define-alien-routine ("utimensat" %utimensat) sb-alien:int
  (dirfd sb-alien:int)
  (pathname sb-alien:c-string)
  (times (* (sb-alien:struct %timespec)))
  (flags sb-alien:int))

(defconstant +at-fdcwd+ -100)

(defun set-file-ns (path atime-ns mtime-ns)
  (sb-alien:with-alien ((ts (array (sb-alien:struct %timespec) 2)))
    (multiple-value-bind (as an) (floor atime-ns 1000000000)
      (setf (sb-alien:slot (sb-alien:deref ts 0) 'tv-sec) as
            (sb-alien:slot (sb-alien:deref ts 0) 'tv-nsec) an))
    (multiple-value-bind (ms mn) (floor mtime-ns 1000000000)
      (setf (sb-alien:slot (sb-alien:deref ts 1) 'tv-sec) ms
            (sb-alien:slot (sb-alien:deref ts 1) 'tv-nsec) mn))
    (let ((rc (%utimensat +at-fdcwd+ path (sb-alien:cast ts (* (sb-alien:struct %timespec))) 0)))
      (unless (zerop rc)
        (error "utimensat(~a) failed (~a)" path rc)))))

(let* ((args (cli-positional-args))
       (ours (resolve-ours "stat" "../../bin/stat" *load-truename* (first args)))
       (gnu "/usr/bin/stat"))
  (flet ((check-stat (argv &key extra-env cwd stdin label)
           (check-gnu gnu ours argv
                      :canonical "stat"
                      :minimal-env t
                      :extra-env (append '(("TZ" . "UTC0")) extra-env)
                      :cwd cwd
                      :stdin stdin
                      :strip-report-bugs t
                      :label label))
         (assert-ours (argv expected-out &key extra-env cwd label)
           (multiple-value-bind (out err rc)
               (run-prog ours argv
                         :minimal-env t
                         :extra-env (append '(("TZ" . "UTC0")) extra-env)
                         :cwd cwd
                         :canonical "stat")
             (check-cond (and (eql rc 0) (string= out expected-out) (string= err ""))
                         (or label "ours")
                         "~s rc=~a out=~s (exp ~s) err=~s"
                         argv rc out expected-out err))))
    ;; 1. CLI options & error diagnostics
    (dolist (opt '(()
                   ("--help")
                   ("--version")
                   ("--unknown")
                   ("-x")
                   ("-c")
                   ("--cached=bad" ".")
                   ("--cached=al" "-c%n" ".")
                   ("--cached=never" "-c%n" ".")
                   ("--cached=default" "-c%n" ".")
                   ("no_such_file_xyz_123")
                   ("-f" "no_such_file_xyz_123")))
      (check-stat opt :label "cli"))

    (with-temp-dir (td "stat_test_")
      (let ((f-reg (path-join td "reg"))
            (f-empty (path-join td "empty"))
            (d-sub (path-join td "dir"))
            (l-file (path-join td "link1"))
            (l-dir (path-join td "link2"))
            (f-squote (path-join td "'"))
            (ctrl-name (format nil "a~%~%b~%c"))
            (ts-old (path-join td "ts_1970"))
            (ts-recent (path-join td "ts_recent"))
            (ts-neg (path-join td "ts_neg")))
        (write-bytes-file f-reg (format nil "hello world~%"))
        (touch-file f-empty)
        (sb-posix:mkdir d-sub #o755)
        (sb-posix:symlink "reg" l-file)
        (sb-posix:symlink "dir" l-dir)
        (touch-file f-squote)
        (touch-file (path-join td ctrl-name))

        ;; 2. Default, terse, filesystem, char device, symlink dereference
        (dolist (flags '(() ("-t") ("-L") ("-f") ("-f" "-t")))
          (check-stat (append flags '("reg" "empty" "dir" "link1")) :cwd td :label "formats"))
        (when (probe-file "/dev/null")
          (check-stat '("/dev/null") :label "chrdev")
          (check-stat '("-t" "/dev/null") :label "chrdev-t"))

        ;; 3. Trailing slash tests (stat-slash.sh)
        (dolist (argv '(("--format=%n" "link1")
                        ("--format=%n" "link1/")
                        ("--format=%F" "link2")
                        ("-L" "--format=%F" "link2")
                        ("--format=%F" "link2/")))
          (check-stat argv :cwd td :label "slash"))

        ;; 4. Stdin '-' (stat-hyphen.sh)
        (let ((data (read-bytes-file f-reg)))
          (check-stat '("--format=%n %F %s" "-") :stdin data :label "stdin-ok")
          (check-stat '("-f" "-") :stdin data :label "stdin-fs-err"))

        ;; 5. Mount point (%m) and all file/fs format specifiers
        (check-stat '("-c" "%m %n %Qn %d %D %Hd %Ld %i %a %#a %A %f %F %h %u %U %g %G %s %r %R %Hr %Lr %t %T %B %b %o"
                      "reg" "/dev/null" "/")
                    :cwd td :label "all-specs")
        (check-stat '("-f" "-c" "%n %Qn %i %l %t %T %b %f %a %s %S %c %d %Z" ".")
                    :cwd td :label "all-fs-specs")

        ;; 6. Printf escapes and early-flush invalid directives (stat-printf.pl)
        (dolist (c '(("--printf=\\n" ".")
                     ("--printf=%n" ".")
                     ("--printf=\\0%n\\0" ".")
                     ("--printf=\\\\" ".")
                     ("--printf=\\0" ".")
                     ("--printf=\\a\\b\\e\\f\\n\\r\\t\\v\\\"\\\\" ".")
                     ("--printf=\\012\\377" ".")
                     ("--printf=.\\012a\\377b" ".")
                     ("--printf=\\x34\\xf" ".")
                     ("--printf=.\\x18p\\xfq" ".")
                     ("--printf=\\x" ".")
                     ("--format=%n" ".")
                     ("--format=%n" "." ".")
                     ("--printf=%" ".")
                     ("--printf=%%" ".")
                     ("--printf=\\" ".")
                     ("--printf=%9%" ".")
                     ("--printf=%9" ".")
                     ("--printf=a%9" ".")
                     ("--printf=a%9%" ".")
                     ("--printf=%n%9" ".")
                     ("--format=a%9" ".")
                     ("--format=%Qn" ".")
                     ("--format=%99Q" ".")))
          (check-stat c :cwd td :label "printf"))
        (assert-ours '("--printf=\\400\\777" ".")
                     (map 'string #'code-char '(0 255))
                     :cwd td :label "octal-mask")
        (assert-ours '("-c" "%2147483648.2Y:%10.2147483648Y" ".")
                     (format nil ":~%")
                     :cwd td :label "too-wide-epoch")

        ;; 7. Format trailing % (stat-fmt.sh) & QUOTING_STYLE lazy validation
        (loop for i from 1 below 20
              do (check-stat (list (concatenate 'string "--form=" (make-string (1- i) :initial-element #\Space) "%")
                                   ".")
                             :label "trail-pct"))
        (check-stat '("-c%N" "'") :cwd td :label "qs-default")
        (check-stat '("-c%N" "'") :extra-env '(("QUOTING_STYLE" . "locale")) :cwd td :label "qs-locale")
        (check-stat '("-c%Qn" "'") :extra-env '(("QUOTING_STYLE" . "locale")) :cwd td :label "qs-qn-locale")
        (check-stat (list "-c%N" ctrl-name) :cwd td :label "qs-ctrl")
        (check-stat (list ctrl-name) :cwd td :label "qs-ctrl-default")
        (check-stat (list "--terse" ctrl-name) :cwd td :label "qs-ctrl-terse")
        (dolist (style '("" "abcdef" "c" "literal"))
          (check-stat '("-c%%%N" "'")
                      :extra-env (list (cons "QUOTING_STYLE" style))
                      :cwd td
                      :label (concatenate 'string "qs-" style))
          (check-stat '("-c%%N" "'")
                      :extra-env (list (cons "QUOTING_STYLE" style))
                      :cwd td
                      :label (concatenate 'string "qs-lazy-" style)))

        ;; 8. Nanoseconds & pre-epoch timestamps (stat-nanoseconds.sh)
        (touch-file ts-old)
        (set-file-ns ts-old 67413023456789 67413023456789)
        (touch-file ts-recent)
        (set-file-ns ts-recent 1777863721987654321 1777863721987654321)
        (touch-file ts-neg)
        (set-file-ns ts-neg -876543211 -876543211)

        (dolist (f '("%Y" "%.Y" "%.1Y" "%.3Y" "%.6Y" "%.9Y" "%13.6Y" "%013.6Y"
                     "%-13.6Y" "%18.10Y" "%I18.10Y" "%018.10Y" "%-18.10Y" "%y" "%w" "%W"))
          (check-stat (list "-c" f ts-old) :label "ns-old")
          (check-stat (list "-c" f ts-old)
                      :extra-env '(("TZ" . "America/New_York"))
                      :label "ns-tz"))
        (dolist (f '("%Y" "%.Y" "%.1Y" "%.3Y" "%.6Y" "%.9Y" "%y" "%w" "%W"))
          (check-stat (list "-c" f ts-recent) :label "ns-recent"))
        (dolist (f '("%Y" "%.Y" "%.9Y" "%18.10Y" "%I18.10Y" "%018.10Y" "%-18.10Y"
                     "%y" "%w" "%W"))
          (check-stat (list "-c" f ts-neg) :label "ns-neg"))
        ;; Fixed bugs relative to GNU stat 9.12: no bogus trailing spaces on
        ;; width overflow, and negative epoch timestamps round toward -infinity.
        (dolist (pair '(("%13.6Y" "1777863721.987654")
                        ("%013.6Y" "1777863721.987654")
                        ("%-13.6Y" "1777863721.987654")
                        ("%18.10Y" "1777863721.9876543210")
                        ("%I18.10Y" "1777863721.9876543210")
                        ("%018.10Y" "1777863721.9876543210")
                        ("%-18.10Y" "1777863721.9876543210")))
          (assert-ours (list "-c" (first pair) ts-recent)
                       (format nil "~a~%" (second pair))
                       :label "ns-width-overflow"))
        (dolist (pair '(("%.1Y" "-0.9")
                        ("%.3Y" "-0.877")
                        ("%.6Y" "-0.876544")
                        ("%13.6Y" "    -0.876544")
                        ("%013.6Y" "-00000.876544")
                        ("%-13.6Y" "-0.876544    ")))
          (assert-ours (list "-c" (first pair) ts-neg)
                       (format nil "~a~%" (second pair))
                       :label "ns-neg-floor"))
        (let ((ts-edge1 (path-join td "ts_edge1"))
              (ts-edge2 (path-join td "ts_edge2")))
          (touch-file ts-edge1)
          (set-file-ns ts-edge1 -50000000 -50000000)
          (touch-file ts-edge2)
          (set-file-ns ts-edge2 -999999999 -999999999)
          (assert-ours (list "-c" "%.1Y" ts-edge1 ts-edge2)
                       (format nil "-0.1~%-1.0~%")
                       :label "ns-neg-boundary")))))

    (report-and-exit)))
