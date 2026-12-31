;;; cli-options.cl -- command line parsing for nl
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

;;; Code:

(in-package #:nl.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (nl-config (:copier nil))
  "The files and settings from the command line."
  (files nil :type list)
  (numberer (make-numberer) :type numberer))

(defconstant +int-min+ (- (ash 1 63)))
(defconstant +int-max+ (1- (ash 1 63)))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("header-numbering"     :required #\h)
    ("body-numbering"       :required #\b)
    ("footer-numbering"     :required #\f)
    ("starting-line-number" :required #\v)
    ("line-increment"       :required #\i)
    ("no-renumber"          nil       #\p)
    ("join-blank-lines"     :required #\l)
    ("number-separator"     :required #\s)
    ("number-width"         :required #\w)
    ("number-format"        :required #\n)
    ("section-delimiter"    :required #\d)
    ("help"                 nil       :help)
    ("version"              nil       :version)))

(defparameter *short-options* "h:b:f:v:i:pl:s:w:n:d:")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Write each FILE to standard output, with line numbers added.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -b, --body-numbering=STYLE      use STYLE for numbering body lines
  -d, --section-delimiter=CC      use CC for logical page delimiters
  -f, --footer-numbering=STYLE    use STYLE for numbering footer lines
  -h, --header-numbering=STYLE    use STYLE for numbering header lines
  -i, --line-increment=NUMBER     line number increment at each line
  -l, --join-blank-lines=NUMBER   group of NUMBER empty lines counted as one
  -n, --number-format=FORMAT      insert line numbers according to FORMAT
  -p, --no-renumber               do not reset line numbers for each section
  -s, --number-separator=STRING   add STRING after (possible) line number
  -v, --starting-line-number=NUMBER  first line number for each section
  -w, --number-width=NUMBER       use NUMBER columns for line numbers
      --help
         display this help and exit
      --version
         output version information and exit

Default options are: -bt -d'\\:' -fn -hn -i1 -l1 -n'rn' -s<TAB> -v1 -w6

CC are two delimiter characters used to construct logical page delimiters;
a missing second character implies ':'.  As a GNU extension one can specify
more than two characters, and also specifying the empty string (-d '')
disables section matching.

STYLE is one of:

  a      number all lines
  t      number only nonempty lines
  n      number no lines
  pBRE   number only lines that contain a match for the basic regular
         expression, BRE

FORMAT is one of:

  ln     left justified, no leading zeros
  rn     right justified, no leading zeros
  rz     right justified, leading zeros

~%~?" *invocation-name* *help-header* '("nl")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "nl" "Scott Bartram and David MacKenzie" stream))


;;; Numbers

(defun %number (string what low high &key clamp)
  "Parse STRING and return the number.

WHAT   is the first part of the error message.
LOW    is the smallest number allowed.
HIGH   is the largest number allowed.
CLAMP  is true to return HIGH for a number above it.

If STRING is not an allowed number, print an error and exit."
  (declare (type string string))
  ;; The number can be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (number end) (parse-integer string :junk-allowed t)
    ;; The whole string has to be read.  PARSE-INTEGER also reads blanks after
    ;; the number, which GNU nl does not allow, so the last one is checked.
    (unless (and number
                 (= end (length string))
                 (digit-char-p (char string (1- end))))
      (setf number nil))
    (cond ((and number (<= low number high)) number)
          ((and number clamp (> number high)) high)
          (t (diag "~a: ~a~@[: ~a~]" what (quote-arg string)
                   (cond ((null number) nil)
                         ((or (> number high) (= low +int-min+))
                          (strerror sb-posix:eoverflow))
                         (t (strerror sb-posix:erange))))
             (throw 'nl-exit 1)))))


;;; Styles and formats

(defun %pattern-style (pattern)
  "Compile PATTERN, a basic regular expression, into a style.
If it is not valid, print an error and exit."
  (declare (type string pattern))
  ;; The condition is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (compile-style (system-octets pattern) (utf8-locale-p))
    (invalid-regexp (e)
      (diag "~a" (invalid-regexp-message e))
      (throw 'nl-exit 1))))

(defun %style (value section)
  "Return the style for VALUE, the argument of -h, -b or -f.

SECTION is \"header\", \"body\" or \"footer\", for the error message.
If VALUE is not a style, print an error and return NIL."
  (declare (type string value)
           (type string section))
  ;; The argument is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case (and (plusp (length value)) (char value 0))
    (#\a :all)
    (#\t :nonempty)
    (#\n :none)
    (#\p (%pattern-style (subseq value 1)))
    (t (diag "invalid ~a numbering style: ~a" section (quote-arg value))
       nil)))

(defun %format (value)
  "Return the number format for VALUE.
If VALUE is not a format, print an error and return NIL."
  (declare (type string value))
  ;; The argument is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((string= value "ln") :ln)
        ((string= value "rn") :rn)
        ((string= value "rz") :rz)
        (t (diag "invalid line numbering format: ~a" (quote-arg value))
           nil)))


;;; Options

(defun %apply-style (numberer key value)
  "Set the style for the option KEY, which is -h, -b or -f.
Returns NIL if VALUE is not a style."
  (declare (type numberer numberer)
           (type string value))
  (let ((style (%style value (case key
                               (#\h "header")
                               (#\b "body")
                               (t "footer")))))
    (when style
      (case key
        (#\h (setf (numberer-header numberer) style))
        (#\b (setf (numberer-body numberer) style))
        (t (setf (numberer-footer numberer) style)))
      t)))

(defun %apply-number (numberer key value)
  "Set the number for the option KEY, which is -v, -i, -l or -w."
  (declare (type numberer numberer)
           (type string value))
  (case key
    (#\v (setf (numberer-start numberer)
               (%number value "invalid starting line number"
                        +int-min+ +int-max+)))
    (#\i (setf (numberer-increment numberer)
               (%number value "invalid line number increment"
                        +int-min+ +int-max+)))
    (#\l (setf (numberer-join numberer)
               (%number value "invalid line number of blank lines"
                        0 most-positive-fixnum :clamp t)))
    (#\w (setf (numberer-width numberer)
               (%number value "invalid line number field width"
                        1 #x7fffffff)))))

(defun %apply-option (numberer key value)
  "Apply the option KEY with its argument VALUE to NUMBERER.
Returns NIL if VALUE is not allowed, after printing an error."
  (declare (type numberer numberer))
  ;; VALUE is NIL if the argument is missing, and that error is already
  ;; printed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case (if (or value (eql key #\p)) key :missing)
    ((#\h #\b #\f) (%apply-style numberer key value))
    ((#\v #\i #\l #\w) (%apply-number numberer key value) t)
    (#\n (let ((format (%format value)))
           (when format
             (setf (numberer-format numberer) format))))
    (#\p (setf (numberer-renumber numberer) nil) t)
    (#\s (setf (numberer-separator numberer) (system-octets value)) t)
    (#\d (setf (numberer-delimiter numberer)
               (section-delimiter (system-octets value) (utf8-locale-p)))
         t)))

(defun parse-cli-args (args)
  "Parse ARGS, the command line without the program name.

Returns the config and the action, which is :HELP, :VERSION or NIL.
Exits on a usage error."
  (declare (type list args))
  (let* ((config (make-nl-config))
         (numberer (nl-config-numberer config))
         (ok t))
    (flet ((complain (control &rest args)
             (apply #'diag control args)
             (setf ok nil)))
      (setf (nl-config-files config)
            (with-cli-args (args :long *long-options*
                                 :short *short-options*
                                 :fail #'complain
                                 :key key
                                 :value value)
              ((:help :version)
               (return-from parse-cli-args (values config key)))
              (t
               (unless (%apply-option numberer key value)
                 (setf ok nil))))))
    ;; Report all bad options before exiting, as GNU nl does.
    (unless ok
      (write-try-help)
      (throw 'nl-exit 1))
    (values config nil)))

;;; cli-options.cl ends here
