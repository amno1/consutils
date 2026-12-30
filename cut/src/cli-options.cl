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

;;; The command line of cut.

;;; Code:

(in-package #:cut.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (cut-config (:copier nil))
  "What the command line asked for."
  (files nil :type list)
  (mode nil :type (member nil :bytes :chars :fields))
  (list nil :type (or null cstring))
  (delim nil :type (or null (simple-array (unsigned-byte 8) (*))))
  (no-partial nil :type boolean)
  (out-delim nil :type (or null string))
  (suppress nil :type boolean)
  (complement nil :type boolean)
  (zero nil :type boolean)
  (whitespace nil :type (member nil :untrimmed :trimmed))
  (big-f nil :type boolean))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"            :required #\b)
    ("characters"       :required #\c)
    ("fields"           :required #\f)
    ("delimiter"        :required #\d)
    ("no-partial"       nil       #\n)
    ("only-delimited"   nil       #\s)
    ("output-delimiter" :required #\O)
    ("complement"       nil       :complement)
    ("zero-terminated"  nil       #\z)
    ("whitespace-delimited" :optional #\w)
    ("help"             nil       :help)
    ("version"          nil       :version)))

(defparameter *short-options* "b:c:f:F:d:nsO:wz")

(defun print-help (&optional (stream *standard-output*))
  "Write the --help text to STREAM."
  (format stream "Usage: ~a OPTION... [FILE]...
Print selected parts of lines from each FILE to standard output.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -b, --bytes=LIST
         select only these bytes
  -c, --characters=LIST
         select only these characters
      --complement
         complement the set of selected bytes, characters or fields
  -d, --delimiter=DELIM
         use DELIM instead of TAB for field delimiter
  -f, --fields=LIST
         select only these fields;  also print any line that contains no
         delimiter character, unless the -s option is specified
  -F LIST
         like -f, but also implies -w and -O ' '
  -n, --no-partial
         with -b: don't split multibyte characters
  -O, --output-delimiter=STRING
         use STRING as the output delimiter;
         the default is to use the input delimiter
  -s, --only-delimited
         do not print lines not containing delimiters
  -w, --whitespace-delimited[=trimmed]
         use a run of blank characters as the field delimiter;
         with 'trimmed', ignore leading and trailing blanks
  -z, --zero-terminated
         line delimiter is NUL, not newline
      --help
         display this help and exit
      --version
         output version information and exit

Use one, and only one of -b, -c, -f or -F.  Each LIST is made up of one
range, or many ranges separated by commas.  Selected input is written
in the same order that it is read, and is written exactly once.
Each range is one of:

  N     N'th byte, character or field, counted from 1
  N-    from N'th byte, character or field, to end of line
  N-M   from N'th to M'th (included) byte, character or field
  -M    from first to M'th (included) byte, character or field

~%~?" *invocation-name* *help-header* '("cut")))

(defun print-version (&optional (stream *standard-output*))
  "Write the --version text to STREAM."
  (print-version-info "cut"
                      "David M. Ihnat, David MacKenzie, and Jim Meyering"
                      stream))

(defun %set-list (config mode text)
  "Set the LIST of CONFIG to TEXT, and its MODE. A second list is an error."
  (declare (type cstring text))
  (when (cut-config-mode config)
    (program-usage-failure "only one list may be specified"))
  (setf (cut-config-mode config) mode
        (cut-config-list config) text))

(declaim (ftype (function (cstring) (simple-array (unsigned-byte 8) (*)))
                %arg-bytes))
(defun %arg-bytes (text)
  "Raw bytes of CLI or REPL string TEXT. CLI arguments are read as raw bytes
via CONSLIB.COMMON:READ-NAMES-AS-BYTES (Latin-1 code points 0..255), while
REPL strings containing code points >= 256 are encoded as UTF-8."
  (declare (type cstring text))
  (the (values (simple-array (unsigned-byte 8) (*)) &optional)
       (if (every (lambda (c) (< (char-code c) 256)) text)
           (string-bytes text)
           (to-octets text))))

(defun %set-delimiter (config text)
  "Set the input delimiter of CONFIG to TEXT (one character in the active
locale, or NUL when empty)."
  (declare (type cstring text))
  (let ((bytes (%arg-bytes text)))
    (unless (single-char-bytes-p bytes (utf8-locale-p))
      (program-usage-failure "the delimiter must be a single character"))
    (setf (cut-config-delim config)
          (if (zerop (length bytes))
              (make-array 1 :element-type '(unsigned-byte 8)
                          :initial-element 0)
              bytes))))

(defun %whitespace-mode (value)
  "Return the mode that the -w argument VALUE means: :TRIMMED for 'trimmed' or
an abbreviation of it, and :UNTRIMMED if there is no argument. Any other VALUE
is a usage error."
  (if (null value)
      :untrimmed
      (multiple-value-bind (mode problem)
          (argmatch value '(("trimmed" . :trimmed)))
        (if problem
            (program-usage-failure
             "~a" (argmatch-message problem value "--whitespace-delimited"
                                    '("trimmed")))
            mode))))

(defun %apply-option (config key value)
  "Apply the option KEY to CONFIG, with its argument VALUE if it has one."
  (case key
    (#\b (%set-list config :bytes value))
    (#\c (%set-list config :chars value))
    (#\f (%set-list config :fields value))
    (#\F (%set-list config :fields value)
         (setf (cut-config-big-f config) t))
    (#\n (setf (cut-config-no-partial config) t))
    (#\w (setf (cut-config-whitespace config) (%whitespace-mode value)))
    (#\d (%set-delimiter config value))
    (#\O (setf (cut-config-out-delim config) value))
    (#\s (setf (cut-config-suppress config) t))
    (#\z (setf (cut-config-zero config) t))
    (:complement (setf (cut-config-complement config) t))))

(defun %imply-whitespace (config)
  "Apply what -F implies to CONFIG: split fields at blanks unless -d or -w was
given, and use a space as output delimiter unless -O was given."
  (when (cut-config-big-f config)
    (unless (or (cut-config-delim config) (cut-config-whitespace config))
      (setf (cut-config-whitespace config) :untrimmed))
    (unless (cut-config-out-delim config)
      (setf (cut-config-out-delim config) " "))))

(defun %check-config (config)
  "Exit with a usage error if the options in CONFIG do not go together."
  (let ((mode (cut-config-mode config)))
    (cond
      ((and (cut-config-delim config) (cut-config-whitespace config))
       (program-usage-failure "-d and -w are mutually exclusive"))
      ((null mode)
       (program-usage-failure
        "you must specify a list of bytes, characters, or fields"))
      ((and (or (cut-config-delim config) (cut-config-whitespace config))
            (not (eq mode :fields)))
       (program-usage-failure "an input delimiter makes sense~%~
                               ~aonly when operating on fields" #\Tab))
      ((and (cut-config-suppress config) (not (eq mode :fields)))
       (program-usage-failure "suppressing non-delimited lines makes sense~%~
                               ~aonly when operating on fields" #\Tab)))))

(defun parse-cli-args (args)
  "Parse ARGS, the command line without the program name. Returns CONFIG and
ACTION, which is :HELP, :VERSION or NIL. A usage error exits."
  (declare (type list args))
  (let ((config (make-cut-config)))
    (setf (cut-config-files config)
          (with-cli-args (args :long *long-options*
                               :short *short-options*
                               :fail #'usage-failure
                               :diag-long-arg-p t
                               :key key
                               :value value)
            ((:help :version)
             (return-from parse-cli-args (values config key)))
            ((#\b #\c #\f #\F #\d #\O #\n #\s #\w #\z :complement)
             (%apply-option config key value))))
    (%check-config config)
    (%imply-whitespace config)
    (values config nil)))

;;; cli-options.cl ends here
