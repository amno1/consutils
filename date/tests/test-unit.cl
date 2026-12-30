;;; test-unit.cl — Unit and regression tests for :date / :date/api.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)
  (require :sb-posix))

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(let* ((test-dir (make-pathname :directory (pathname-directory *load-truename*)))
       (date-dir (truename (merge-pathnames "../" test-dir))))
  (pushnew date-dir asdf:*central-registry* :test #'equal)
  (let ((asd (merge-pathnames "date.asd" date-dir))
        (common-asd (merge-pathnames "../../conslib/conslib.asd" date-dir))
        (cc-asd (merge-pathnames "../../character-classes/character-classes.asd" date-dir)))
    (when (probe-file common-asd) (asdf:load-asd common-asd))
    (when (probe-file cc-asd) (asdf:load-asd cc-asd))
    (asdf:load-asd asd))
  (asdf:load-system "date/cli"))

(defpackage #:consutils.tests.date-unit
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.date-unit)

(defparameter *ours*
  (resolve-ours "date" "../../bin/date" *load-truename* nil))

(defun drain-fd (rfd)
  (let ((buf (make-array 512 :element-type '(unsigned-byte 8)))
        (out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (loop
      (let ((n (sb-posix:read rfd (sb-sys:vector-sap buf) (length buf))))
        (when (zerop n) (return))
        (dotimes (i n)
          (vector-push-extend (aref buf i) out))))
    (bytes->latin1 out)))

(defun capture-fd2 (thunk)
  "Invoke THUNK while capturing bytes written to POSIX fd 2."
  (multiple-value-bind (rfd wfd) (sb-posix:pipe)
    (let ((saved-fd2 (sb-posix:dup 2)))
      (unwind-protect
           (progn
             (sb-posix:dup2 wfd 2)
             (sb-posix:close wfd)
             (setf wfd nil)
             (let ((vals (multiple-value-list (funcall thunk))))
               (sb-posix:dup2 saved-fd2 2)
               (values (drain-fd rfd) vals)))
        (ignore-errors (sb-posix:dup2 saved-fd2 2))
        (ignore-errors (sb-posix:close saved-fd2))
        (when wfd (ignore-errors (sb-posix:close wfd)))
        (ignore-errors (sb-posix:close rfd))))))

;;; 1. Epoch -1 (1969-12-31 23:59:59 UTC)
(check-eq "%tm-to-epoch -1 UTC" '(-1 t)
          (multiple-value-list (date.api::%tm-to-epoch 1969 12 31 23 59 59 0)))
(check-eq "%local-epoch -1 UTC" -1
          (date.api::with-tz "UTC0"
            (date.api::%local-epoch 1969 12 31 23 59 59 -1)))
(check-eq "parse-datetime 1969-12-31 23:59:59 UTC0" '(-1 0 t)
          (multiple-value-list
           (date.api:parse-datetime "1969-12-31 23:59:59" "UTC0")))
(check-eq "parse-datetime 1969-12-31 23:59:59 +0200" '(-7201 0 t)
          (multiple-value-list
           (date.api:parse-datetime "1969-12-31 23:59:59 +0200" "UTC0")))

;;; 2. Multiple output formats CLI rejection
(dolist (argv '(("-R" "-I" "-d" "@0")
                ("-I" "-R" "-d" "@0")
                ("-I" "--rfc-3339=date" "-d" "@0")
                ("--rfc-3339=seconds" "-I" "-d" "@0")))
  (multiple-value-bind (out err rc) (run-prog *ours* argv)
    (check-eq (format nil "multi-fmt rc ~s" argv) 1 rc)
    (check-eq (format nil "multi-fmt stdout ~s" argv) "" out)
    (check-eq (format nil "multi-fmt stderr ~s" argv)
              (format nil "date: multiple output formats specified~%")
              err)))

;;; 3. Numeric TZ minutes < 60 and double time zones rejected
(check-eq "tz +0199 rejected" '(nil nil nil)
          (multiple-value-list
           (date.api:parse-datetime "2026-01-01 12:00+0199" "UTC0")))
(check-eq "tz -00:75 rejected" '(nil nil nil)
          (multiple-value-list
           (date.api:parse-datetime "2026-01-01 12:00 -00:75" "UTC0")))
(check-cond "tz +24:00 allowed"
            (nth-value 2 (date.api:parse-datetime "2026-01-01 12:00+24:00" "UTC0")))
(check-eq "double tz 12:00+0200Z rejected" '(nil nil nil)
          (multiple-value-list
           (date.api:parse-datetime "2026-01-01 12:00+0200Z" "UTC0")))

;;; 4. Leading zeros and sign in parse-int / %parse-epoch-string
(check-eq "parse-int leading zeros" 1
          (date.api::parse-int "0000000000001"))
(check-eq "parse-int 12-digit negative" -100000000000
          (date.api::parse-int "-100000000000"))
(check-eq "parse-int negative leading zeros" -5
          (date.api::parse-int "-0000000000005"))
(check-eq "parse-int all zeros" 0
          (date.api::parse-int "00000000000000"))
(check-eq "parse-datetime @0000000000000000001" '(1 0 t)
          (multiple-value-list
           (date.api:parse-datetime "@0000000000000000001" "UTC0")))
(multiple-value-bind (s ns ok)
    (date.api:parse-datetime "0000000002026-01-01" "UTC0")
  (check-eq "leading zero year ok" t ok)
  (check-eq "leading zero year formatted" "2026-01-01"
            (date.api:format-date "%Y-%m-%d" s ns "UTC0" t)))

;;; 5. @EPOCH + relative offsets and comma decimals
(check-eq "@0 + 1 day" '(86400 0 t)
          (multiple-value-list (date.api:parse-datetime "@0 + 1 day" "UTC0")))
(check-eq "@1700000000 1 hour ago" '(1699996400 0 t)
          (multiple-value-list
           (date.api:parse-datetime "@1700000000 1 hour ago" "UTC0")))
(check-eq "@1,5" '(1 500000000 t)
          (multiple-value-list (date.api:parse-datetime "@1,5" "UTC0")))
(check-eq "@-1,25" '(-2 750000000 t)
          (multiple-value-list (date.api:parse-datetime "@-1,25" "UTC0")))
(check-eq "@0 2026 rejected" '(nil nil nil)
          (multiple-value-list (date.api:parse-datetime "@0 2026" "UTC0")))
(check-eq "@0 2026-01-01 rejected" '(nil nil nil)
          (multiple-value-list (date.api:parse-datetime "@0 2026-01-01" "UTC0")))

;;; 6. 5+ digit comma year & 3-digit slash year
(multiple-value-bind (s ns ok) (date.api:parse-datetime "Jan 5, 10000" "UTC0")
  (declare (ignore ns))
  (check-eq "Jan 5, 10000 ok" t ok)
  (multiple-value-bind (y m d) (date.api::%epoch-to-tm-fields s "UTC0")
    (check-eq "Jan 5, 10000 ymd" '(10000 1 5) (list y m d))))
(multiple-value-bind (s ns ok) (date.api:parse-datetime "1/2/123" "UTC0")
  (declare (ignore ns))
  (check-eq "1/2/123 ok" t ok)
  (multiple-value-bind (y m d) (date.api::%epoch-to-tm-fields s "UTC0")
    (check-eq "1/2/123 ymd" '(123 1 2) (list y m d))))
(multiple-value-bind (s ns ok) (date.api:parse-datetime "1/2/999" "UTC0")
  (declare (ignore ns))
  (check-eq "1/2/999 ok" t ok)
  (multiple-value-bind (y m d) (date.api::%epoch-to-tm-fields s "UTC0")
    (check-eq "1/2/999 ymd" '(999 1 2) (list y m d))))

;;; 7. %dt-zone-name-fits-p date & 30-min DST check
(check-eq "Lord Howe winter name in summer rejected" '(nil nil nil)
          (multiple-value-list
           (date.api:parse-datetime "2026-01-01 12:00 LHST" "Australia/Lord_Howe")))
(check-eq "Lord Howe summer name in winter rejected" '(nil nil nil)
          (multiple-value-list
           (date.api:parse-datetime "2026-07-01 12:00 LHDT" "Australia/Lord_Howe")))
(check-cond "Lord Howe LHDT in Jan accepted"
            (nth-value 2 (date.api:parse-datetime "2026-01-01 12:00 LHDT"
                                                  "Australia/Lord_Howe")))
(date.api::with-tz "America/New_York"
  (let ((st (date.api::make-dt-state :year 2026 :month 7 :day 1
                                     :hour 12 :min 0 :sec 0 :local-dst 1)))
    (check-eq "%dt-zone-name-fits-p checks passed y/m/d"
              nil
              (date.api::%dt-zone-name-fits-p st 2026 1 1))))

;;; 8. Unchecked %localtime-r null returns & huge offsets
(check-eq "%epoch-to-tm-fields overflow returns NILs"
          '(nil nil nil nil nil nil nil nil)
          (multiple-value-list
           (date.api::%epoch-to-tm-fields most-positive-fixnum "UTC0")))
(check-eq "%zone-at overflow returns nil" nil
          (date.api::%zone-at most-positive-fixnum))
(check-eq "%utc-offset overflow returns nil" nil
          (date.api::%utc-offset most-positive-fixnum))
(check-eq "format-date overflow returns nil" nil
          (date.api:format-date "%Y" most-positive-fixnum 0 "UTC0" t))
(check-eq "@999999999999999999 + 1 day returns invalid" '(nil nil nil)
          (multiple-value-list
           (date.api:parse-datetime "@999999999999999999 + 1 day" "UTC0")))
(let ((huge-rel (with-output-to-string (out)
                  (write-string "2026-01-01" out)
                  (dotimes (i 100)
                    (write-string " + 1000000000000 hours" out)))))
  (check-eq "repeated huge rel-seconds no overflow" '(nil nil nil)
            (multiple-value-list (date.api:parse-datetime huge-rel "UTC0"))))

;;; 9. Batch out-fd & format-date NIL error return & whitespace classes
(with-temp-dir (dir "date-unit-")
  (let ((batch (path-join dir "in.txt")))
    (write-bytes-file batch (format nil "@0~%@86400~%"))
    (multiple-value-bind (rfd wfd) (sb-posix:pipe)
      (unwind-protect
           (let ((cfg (date.driver::make-date-config :batch-file batch
                                             :format "%F"
                                             :tzstring "UTC0")))
             (check-eq "batch custom out-fd rc" 0 (date.driver::run cfg :out-fd wfd))
             (sb-posix:close wfd)
             (setf wfd nil)
             (check-eq "batch custom out-fd content"
                       (format nil "1970-01-01~%1970-01-02~%")
                       (drain-fd rfd)))
        (when wfd (ignore-errors (sb-posix:close wfd)))
        (ignore-errors (sb-posix:close rfd))))))

(let ((conslib.common:*program-name* "date"))
  (multiple-value-bind (err vals)
      (capture-fd2
       (lambda ()
         (date.driver::run (date.driver::make-date-config :datestr "@999999999999999999"
                                          :format "%Y"
                                          :tzstring "UTC0"))))
    (check-eq "out-of-range format-date run rc" '(1) vals)
    (check-cond "out-of-range format-date diag"
                (starts-with-p err "date: time 999999999999999999 is out of range"))))

(check-eq "formfeed/vtab trimmed around @42" '(42 0 t)
          (multiple-value-list
           (date.api:parse-datetime (format nil "~c@42~c" #\Page (code-char 11))
                                    "UTC0")))
(check-cond "formfeed after inline TZ"
            (nth-value 2 (date.api:parse-datetime
                          (format nil "TZ=\"UTC0\"~c2026-01-01" #\Page) nil)))

;;; 10. %adjust-resolution fast path
(let ((s "%Y-%m-%d"))
  (check-cond "adjust-resolution returns input object without %-N"
              (eq s (date.api:adjust-resolution s))))

(report-and-exit)
