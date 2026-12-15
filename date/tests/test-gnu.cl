;;; test-gnu.cl — Compare the date program (argv[1]) with GNU date.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.date-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.date-gnu)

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

(defun split-ws (str)
  (loop with n = (length str)
        with i = 0
        with out = nil
        while (< i n)
        do (loop while (and (< i n)
                            (member (char str i) '(#\Space #\Tab #\Newline #\Return)))
                 do (incf i))
           (when (< i n)
             (let ((start i))
               (loop while (and (< i n)
                                (not (member (char str i) '(#\Space #\Tab #\Newline #\Return))))
                     do (incf i))
               (push (subseq str start i) out)))
        finally (return (nreverse out))))

(let* ((args (cli-positional-args))
       (ours (resolve-ours "date" "../../bin/date" *load-truename* (first args)))
       (gnu "/usr/bin/date")
       (ts "@1700000000.123456789"))
  (flet ((check-date (argv &key extra-env stdin label)
           (check-gnu gnu ours argv
                      :canonical "date"
                      :extra-env (append '(("TZ" . "UTC0")) extra-env)
                      :stdin stdin
                      :label label)))

    ;; 1. Formatting directives on fixed timestamp
    (dolist (f '("+%Y-%m-%d %H:%M:%S.%N"
                 "+%3N %6N %-N %12N %q %s"
                 "+%z %:z %::z %:::z %Z"
                 "+%a %A %b %B %h %c %x %X %r %R %T %D %F"
                 "+%C %y %g %G %V %U %W %u %w %j %k %l %I %p %P"
                 "+%-m %_m %0m %+5Y %+ %Q %^a %% %n %t"
                 "+%"))
      (check-date (list "-d" ts f) :label "fmt UTC")
      (check-date (list "-d" ts f) :extra-env '(("TZ" . "America/New_York")) :label "fmt NY")
      (check-date (list "-d" ts f) :extra-env '(("TZ" . "Asia/Kolkata")) :label "fmt IST"))

    ;; 2. ISO-8601, RFC-email, RFC-3339, --resolution
    (dolist (spec '("" "hours" "minutes" "date" "seconds" "ns" "h" "m" "d" "s" "n"))
      (let ((arg (if (plusp (length spec)) (concatenate 'string "-I" spec) "-I"))
            (long-arg (if (plusp (length spec))
                          (concatenate 'string "--iso-8601=" spec)
                          "--iso-8601")))
        (check-date (list arg "-d" ts) :label (format nil "-I~a" spec))
        (check-date (list long-arg "-d" ts) :label (format nil "--iso-8601=~a" spec))))

    (dolist (spec '("date" "seconds" "ns" "d" "s" "n"))
      (check-date (list (concatenate 'string "--rfc-3339=" spec) "-d" ts)
                  :label (format nil "--rfc-3339=~a" spec)))

    (check-date (list "-R" "-d" ts) :label "-R")
    (check-date (list "--rfc-email" "-d" ts) :label "--rfc-email")
    (check-date (list "--rfc-822" "-d" ts) :label "--rfc-822")
    (check-date (list "--rfc-2822" "-d" ts) :label "--rfc-2822")
    (check-date '("--resolution") :label "--resolution")

    ;; 3. Date parsing (-d)
    (dolist (ds '("@0"
                  "@-1"
                  "@1700000000"
                  "@1700000000.5"
                  "@1,5"
                  "@0000000000000000001"
                  "@-1.25"
                  "@-0.25"
                  "1969-12-31 23:59:59"
                  "1969-12-31 23:59:59 +0200"
                  "2026-08-14"
                  "0000000002026-01-01"
                  "2026-01-01 + 0000000000005 days"
                  "2026-08-14 02:34:56"
                  "2026-08-14T02:34:56Z"
                  "2026-08-14T02:34:56+02:00"
                  "2026-08-14T02:34:56.123456789-05:00"
                  "12:00+0200Z"
                  "20260814"
                  "08/14/2026"
                  "08/14/26"
                  "14 Aug 2026"
                  "Aug 14, 2026 15:30:00"
                  "Mon, 14 Aug 2006 02:34:56 +0000"
                  "Thu Mar  3 23:05:00 2005"
                  "9am"
                  "12:30pm"
                  "2026-01-15 + 1 month"
                  "2026-01-15 -2 hours"
                  "2026-01-15 2 days ago"
                  "2026-01-15 + 1 week"
                  "TZ=\"America/Los_Angeles\" 2026-06-15 09:00"
                  ""
                  "invalid_date_xyz"
                  "2026-02-30"))
      (check-date (list "-d" ds "+%F %T.%N %z") :label (format nil "-d ~s" ds))
      (check-date (list "-u" "-d" ds "+%F %T.%N %z") :label (format nil "-u -d ~s" ds)))
    (dolist (ds '("1/2/123" "1/2/999" "Jan 5, 10000"))
      (check-date (list "-d" ds "+%s") :label (format nil "-d ~s" ds))
      (check-date (list "-u" "-d" ds "+%s") :label (format nil "-u -d ~s" ds)))

    ;; 4. Reference file (-r), batch file (-f), stdin (-f -)
    (with-temp-dir (tmpdir "date_test_")
      (let ((ref (path-join tmpdir "ref"))
            (batch (path-join tmpdir "dates.txt")))
        (write-bytes-file ref "x")
        (set-file-times-ns ref 1700000000 0 1700000000 987654321)
        (check-date (list "-r" ref "+%F %T.%N %z") :label "-r ref")
        (check-date (list "-r" (path-join tmpdir "missing")) :label "-r missing")

        (write-bytes-file batch
                          (format nil "@1700000000~%2026-05-01~%bad_date~%2026-05-02 12:00Z~%"))
        (check-date (list "-f" batch "+%F %T %z") :label "-f batch")
        (check-date (list "-f" (path-join tmpdir "missing")) :label "-f missing")
        (check-date '("-f" "-" "+%F %T %z")
                    :stdin (format nil "@100~%@200~%")
                    :label "-f stdin")))

    ;; 5. CLI error cases & POSIX operand
    (dolist (c (list '("-x")
                     '("--foo")
                     '("-d")
                     '("-Iinvalid")
                     '("--iso-8601=")
                     '("--rfc-3339=invalid")
                     '("--rfc-3339=hours")
                     '("-d" "now" "-f" "-")
                     '("-d" "now" "-r" "/")
                     '("-d" "now" "--resolution")
                     '("-d" "now" "-s" "now")
                     '("-d" "now" "foo")
                     '("-d" "now" "+%Y" "+%m")
                     '("-R" "+%Y")
                     (list "-I" "seconds" "-d" ts)
                     '("010100002026.00")
                     '("-u" "0101000026")
                     '("invalid_posix")))
      (check-date c :label "cli"))

    ;; 6. Locale check (C vs sv_SE.UTF-8 if installed)
    (multiple-value-bind (loc-out loc-err loc-rc)
        (run-prog "locale" '("-a") :search t)
      (declare (ignore loc-err))
      (when (eql loc-rc 0)
        (let ((have (split-ws loc-out)))
          (loop for loc in '("sv_SE.UTF-8" "en_US.UTF-8" "sv_SE.utf8" "en_US.utf8")
                when (member loc have :test #'string=)
                  do (check-date (list "-d" ts) :extra-env (list (cons "LC_ALL" loc))
                                 :label (format nil "locale ~a" loc))
                     (check-date (list "-R" "-d" ts) :extra-env (list (cons "LC_ALL" loc))
                                 :label (format nil "locale -R ~a" loc))
                     (return)))))

    ;; 7. --help and --version
    (check-help-version ours)
    (report-and-exit)))
