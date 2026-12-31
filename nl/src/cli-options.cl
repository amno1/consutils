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
