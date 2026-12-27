;;; cli-options.cl -- the command line of head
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

;;; The options, and the old form `head -5q', which is only understood as the
;;; first argument.

;;; Code:

(in-package :head)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (head-config (:copier nil))
  (files nil :type list)
  (count 10 :type fixnum)
  (lines t :type boolean)
  (delim 10 :type (unsigned-byte 8))
  (elide nil :type boolean)
  (headers :several))               ; :SEVERAL, :ALWAYS or :NEVER

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"               :required #\c)
    ("lines"               :required #\n)
    ("-presume-input-pipe" nil       :presume-pipe)
    ("quiet"               nil       #\q)
    ("silent"              nil       #\q)
    ("verbose"             nil       #\v)
    ("zero-terminated"     nil       #\z)
    ("help"                nil       :help)
    ("version"             nil       :version)))

(defparameter *short-options* "c:n:qvz0123456789")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Print the first 10 lines of each FILE to standard output.
With more than one FILE, precede each with a header giving the file name.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -c, --bytes=[-]NUM
         print the first NUM bytes of each file;
         with the leading '-', print all but the last NUM bytes of each file
  -n, --lines=[-]NUM
         print the first NUM lines instead of the first 10;
         with the leading '-', print all but the last NUM lines of each file
  -q, --quiet, --silent
         never print headers giving file names
  -v, --verbose
         always print headers giving file names
  -z, --zero-terminated
         line delimiter is NUL, not newline
      --help
         display this help and exit
      --version
         output version information and exit

NUM may have a multiplier suffix:
b 512, kB 1000, K 1024, MB 1000*1000, M 1024*1024,
GB 1000*1000*1000, G 1024*1024*1024, and so on for T, P, E, Z, Y, R, Q.
Binary prefixes can be used, too: KiB=K, MiB=M, and so on.
~%~?" *invocation-name* *help-header* '("head")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "head" "David MacKenzie and Jim Meyering" stream))

(defun %set-count (config string lines)
  "Set the count of CONFIG to the number that STRING spells.
LINES says whether it is a number of lines or of bytes."
  (declare (type head-config config)
           (type string string))
  ;; The parsed size may be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (size problem)
      (parse-scaled-size string "bkKmMGTPEZYRQ")
    (when (member problem '(:invalid :invalid-suffix))
      (diag "invalid number of ~a: ~a"
            (if lines "lines" "bytes") (quote-arg string))
      (throw 'head-exit 1))
    (setf (head-config-lines config) lines
          (head-config-count config)
          (if problem
              most-positive-fixnum
              (min (the unsigned-byte size) most-positive-fixnum)))))

(defun %count-option (config value lines)
  "Apply -n or -c with the argument VALUE, which may start with '-'."
  (declare (type head-config config)
           (type string value))
  (with-cstrings (value)
    (let ((elide (and (plusp (length value)) (char= (char value 0) #\-))))
      (setf (head-config-elide config) elide)
      (%set-count config (if elide (subseq value 1) value) lines))))

(defun %apply-flag (config flag)
  "Apply FLAG, one of the option letters that take no argument."
  (declare (type head-config config)
           (type character flag))
  (case flag
    (#\q (setf (head-config-headers config) :never))
    (#\v (setf (head-config-headers config) :always))
    (#\z (setf (head-config-delim config) 0))))

(defun %apply-option (config key value)
  "Apply the option KEY with its argument VALUE to CONFIG."
  (case key
    (#\n (%count-option config value t))
    (#\c (%count-option config value nil))
    (:presume-pipe (setf *presume-input-pipe* t))
    ((#\q #\v #\z) (%apply-flag config key))
    (t (program-usage-failure "invalid trailing option -- ~a" key))))


;;; The old form

(defun %old-letter (config letter)
  "Apply LETTER of the old form to CONFIG and return its multiplier, or NIL."
  (declare (type head-config config)
           (type character letter))
  (case letter
    ((#\b #\k #\m)
     (setf (head-config-lines config) nil)
     letter)
    (#\c (setf (head-config-lines config) nil) nil)
    (#\l (setf (head-config-lines config) t) nil)
    ((#\q #\v #\z) (%apply-flag config letter) nil)
    (t (program-usage-failure "invalid trailing option -- ~a" letter))))

(defun %old-form (config arg)
  "Apply ARG, such as -5 or -3kq, to CONFIG."
  (declare (type head-config config)
           (type simple-string arg))
  ;; The multiplier is kept as a string to join to the digits.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((end (or (position-if-not #'digit-char-p arg :start 1) (length arg)))
         (multiplier nil))
    (declare (type fixnum end))
    (loop for i of-type fixnum from end below (length arg)
          for letter = (char arg i)
          do (let ((found (%old-letter config letter)))
               (cond (found (setf multiplier found))
                     ((char= letter #\c) (setf multiplier nil)))))
    (%set-count config
                (format nil "~a~@[~c~]" (subseq arg 1 end) multiplier)
                (head-config-lines config))))

(defun %old-form-p (arg)
  "True if ARG is '-' and a digit, followed by anything."
  (declare (type string arg))
  (with-cstrings (arg)
    (and (> (length arg) 1)
         (char= (char arg 0) #\-)
         (digit-char-p (char arg 1))
         t)))

(defun parse-cli-args (args)
  "Parse ARGS, the command line without the program name, into
(VALUES CONFIG ACTION) where ACTION is :HELP, :VERSION, or NIL.
Exits on a usage error."
  (declare (type list args))
  (let ((config (make-head-config)))
    (when (and args (%old-form-p (first args)))
      (%old-form config (cstr (pop args))))
    (setf (head-config-files config)
          (with-cli-args (args :long *long-options*
                               :short *short-options*
                               :fail #'usage-failure
                               :diag-long-arg-p t
                               :key key
                               :value value)
            ((:help :version)
             (return-from parse-cli-args (values config key)))
            (t
             (%apply-option config key value))))
    (values config nil)))

;;; cli-options.cl ends here
