;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Command-line option parsing for date: getopt_long with optional argument
;;; for -I/--iso-8601, argmatch for time specs, mutual exclusivity checks,
;;; and +FORMAT / MMDDhhmm[[CC]YY][.ss] operand handling.

;;; Code:

(in-package :date)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (date-config (:copier nil))
  (datestr nil :type (or null string))
  (debug nil :type boolean)
  (batch-file nil :type (or null string))
  (reference nil :type (or null string))
  (get-resolution nil :type boolean)
  (set-datestr nil :type (or null string))
  (set-date nil :type boolean)
  (format nil :type (or null string))
  (format-in-c-locale nil :type boolean)
  (tzstring nil :type (or null string))
  (discarded-datestr nil :type boolean)
  (discarded-set-datestr nil :type boolean)
  (posix-operand nil :type (or null string)))

(defparameter *iso-specs*
  '(("hours"    . "%Y-%m-%dT%H%:z")
    ("minutes"  . "%Y-%m-%dT%H:%M%:z")
    ("date"     . "%Y-%m-%d")
    ("seconds"  . "%Y-%m-%dT%H:%M:%S%:z")
    ("ns"       . "%Y-%m-%dT%H:%M:%S,%N%:z")))

(defparameter *rfc-3339-specs*
  '(("date"     . "%Y-%m-%d")
    ("seconds"  . "%Y-%m-%d %H:%M:%S%:z")
    ("ns"       . "%Y-%m-%d %H:%M:%S.%N%:z")))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("date" :required #\d)
    ("debug" nil :debug)
    ("file" :required #\f)
    ("iso-8601" :optional #\I)
    ("reference" :required #\r)
    ("resolution" nil :resolution)
    ("rfc-email" nil #\R)
    ("rfc-822" nil #\R)
    ("rfc-2822" nil #\R)
    ("rfc-3339" :required :rfc-3339)
    ("set" :required #\s)
    ("uct" nil #\u)
    ("utc" nil #\u)
    ("universal" nil #\u)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [+FORMAT]
  or:  ~a [OPTION]... MMDDhhmm[[CC]YY][.ss]
Display date and time in the given FORMAT.
With -s, or with MMDDhhmm[[CC]YY][.ss], set the date and time first.

Mandatory arguments to long options are mandatory for short options too.
  -d, --date=STRING
         display time described by STRING, not 'now'
      --debug
         annotate the parsed date,
         and warn about questionable usage to standard error
  -f, --file=DATEFILE
         like --date; once for each line of DATEFILE;
         if DATEFILE is -, read names from standard input
  -I[FMT], --iso-8601[=FMT]
         output date/time in ISO 8601 format.
         FMT='date' (default), 'hours', 'minutes', 'seconds', or 'ns'
         for date and time to the indicated precision.
         Example: 2006-08-14T02:34:56-06:00
      --resolution
         output the available resolution of timestamps.
         Example: 0.000000001
  -R, --rfc-email
         output date and time in RFC 5322 format.
         Example: Mon, 14 Aug 2006 02:34:56 +0000
      --rfc-3339=FMT
         output date/time in RFC 3339 format.
         FMT='date', 'seconds', or 'ns'
         for date and time to the indicated precision.
         Example: 2006-08-14 02:34:56-06:00
  -r, --reference=FILE
         display the last modification time of FILE
  -s, --set=STRING
         set time described by STRING
  -u, --utc, --universal
         print or set Coordinated Universal Time (UTC)
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *invocation-name* *help-header* '("date")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "date (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie.
" *version* *copyright-header*))

(defun error-usage (control &rest args)
  (let ((err *error-output*))
    (format err "~a: " *program-name*)
    (apply #'format err control args)
    (format err "~%Try '~a --help' for more information.~%" *invocation-name*)
    (finish-output err)
    (sb-ext:exit :code 1 :abort t)))

(defun %argmatch-time-spec (value option specs)
  (declare (type list specs))
  (with-cstrings (value)
    (let ((exact
           (find-if (lambda (e) (string= value (the cstring (car e)))) specs)))
      (when exact (return-from %argmatch-time-spec (cdr exact)))
      (let ((matches (remove-if-not
                      (lambda (e)
                        (and (<= (length value) (length (the cstring (car e))))
                             (string= value (the cstring (car e))
                                      :end2 (length value))))
                      specs)))
        (cond
          ((null matches)
           (error-usage
            "invalid argument ~a for '~a'~%Valid arguments are:~{~%  - '~a'~}"
            (quote-arg value) option (mapcar #'car specs)))
          ((cdr matches)
           (error-usage
            "ambiguous argument ~a for '~a'~%Valid arguments are:~{~%  - '~a'~}"
            (quote-arg value) option (mapcar #'car specs)))
          (t (cdr (first matches))))))))

(defun %apply-option (config key value)
  (case key
    (#\d
     (when (date-config-datestr config)
       (setf (date-config-discarded-datestr config) t))
     (setf (date-config-datestr config) value))
    (:debug
     (setf (date-config-debug config) t))
    (#\f
     (setf (date-config-batch-file config) value))
    (#\I
     (setf (date-config-format config)
           (if value
               (%argmatch-time-spec value "--iso-8601" *iso-specs*)
               "%Y-%m-%d")
           (date-config-format-in-c-locale config) t))
    (#\r
     (setf (date-config-reference config) value))
    (:resolution
     (setf (date-config-get-resolution config) t))
    (#\R
     (setf (date-config-format config) "%a, %d %b %Y %H:%M:%S %z"
           (date-config-format-in-c-locale config) t))
    (:rfc-3339
     (setf (date-config-format config)
           (%argmatch-time-spec value "--rfc-3339" *rfc-3339-specs*)
           (date-config-format-in-c-locale config) t))
    (#\s
     (when (date-config-set-datestr config)
       (setf (date-config-discarded-set-datestr config) t))
     (setf (date-config-set-datestr config) value
           (date-config-set-date config) t))
    (#\u
     (setf (date-config-tzstring config) "UTC0"))
    (:help
     (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
    (:version
     (print-version) (finish-output) (sb-ext:exit :code 0 :abort t))))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]). Exits 1 on usage errors."
  (let* ((config (make-date-config))
         (operands
           (with-cli-args (args :long *long-options*
                                :short "d:f:I::r:Rs:u"
                                :fail #'usage-failure
                                :key key
                                :value value)
             ((#\d #\f #\I #\r #\R #\s #\u :debug :resolution :rfc-3339 :help
                   :version)
              (%apply-option config key value)))))
    (let ((option-specified-date
            (+ (if (date-config-datestr config) 1 0)
               (if (date-config-batch-file config) 1 0)
               (if (date-config-reference config) 1 0)
               (if (date-config-get-resolution config) 1 0))))
      (when (> option-specified-date 1)
        (error-usage
         "the options to specify dates for printing are mutually exclusive"))
      (when (and (date-config-set-date config) (plusp option-specified-date))
        (error-usage
         "the options to print and set the time may not be used together"))
      (when (and (date-config-discarded-datestr config)
                 (date-config-debug config))
        (diag "only using last of multiple -d options"))
      (when (and (date-config-discarded-set-datestr config)
                 (date-config-debug config))
        (diag "only using last of multiple -s options"))
      (when operands
        (when (cdr operands)
          (error-usage "extra operand ~a" (quote-arg (second operands))))
        (let ((op (the cstring (first operands))))
          (cond
            ((and (plusp (length op)) (char= (char op 0) #\+))
             (when (date-config-format config)
               (diag "multiple output formats specified")
               (sb-ext:exit :code 1 :abort t))
             (setf (date-config-format config) (subseq op 1)))
            ((or (date-config-set-date config) (plusp option-specified-date))
             (error-usage "the argument ~a lacks a leading '+';~%~
                           when using an option to specify date(s), any ~
                           non-option~%~
                           argument must be a format string beginning with '+'"
                          (quote-arg op)))
            (t
             (setf (date-config-posix-operand config) op))))))
    config))

;;; cli-options.cl ends here
