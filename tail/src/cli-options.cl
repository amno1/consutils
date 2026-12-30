;;; cli-options.cl -- the command line of tail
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

;;; The options, and the old form `tail -5f', which is only understood when it
;;; is the only option and at most one file follows it.

;;; Code:

(in-package :tail.cli)

(declaim (optimize (speed 3) (safety 1)))

;; A double float is boxed when read through its accessor.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (tail-config (:copier nil))
  (files nil :type list)
  (count 10 :type index)
  (lines t :type boolean)
  (from-start nil :type boolean)
  (delim 10 :type (unsigned-byte 8))
  (follow nil :type (member nil :descriptor :name))
  (retry nil :type boolean)
  (headers :several :type (member :several :always :never))
  (sleep 1d0 :type double-float)
  (max-unchanged 5 :type index)
  (pids nil :type list)
  (debug nil :type boolean)
  (disable-inotify nil :type boolean))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"               :required #\c)
    ("debug"               nil       :debug)
    ("follow"              :optional :follow)
    ("lines"               :required #\n)
    ("max-unchanged-stats" :required :max-unchanged)
    ("-disable-inotify"    nil       :disable-inotify)
    ("pid"                 :required :pid)
    ("-presume-input-pipe" nil       :presume-pipe)
    ("quiet"               nil       #\q)
    ("retry"               nil       :retry)
    ("silent"              nil       #\q)
    ("sleep-interval"      :required #\s)
    ("verbose"             nil       #\v)
    ("zero-terminated"     nil       #\z)
    ("help"                nil       :help)
    ("version"             nil       :version)))

(defparameter *short-options* "c:n:fFqs:vz0123456789")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Print the last 10 lines of each FILE to standard output.
With more than one FILE, precede each with a header giving the file name.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -c, --bytes=[+]NUM
         output the last NUM bytes;
         or use -c +NUM to output starting with byte NUM of each file
      --debug
         indicate which --follow implementation is used
  -f, --follow[={name|descriptor}]
         output appended data as the file grows;
         an absent option argument means 'descriptor'
  -F
         same as --follow=name --retry
  -n, --lines=[+]NUM
         output the last NUM lines, instead of the last 10;
         or use -n +NUM to skip NUM-1 lines at the start
      --max-unchanged-stats=N
         with --follow=name, reopen a FILE which has not
         changed size after N (default 5) iterations
         to see if it has been unlinked or renamed
         (this is the usual case of rotated log files);
         with inotify, this option is rarely useful
      --pid=PID
         with -f, exit after PID no longer exists;
         can be repeated to watch multiple processes
  -q, --quiet, --silent
         never output headers giving file names
      --retry
         keep trying to open a file if it is inaccessible
  -s, --sleep-interval=N
         with -f, sleep for approximately N seconds
         (default 1.0) between iterations;
         with inotify and --pid=P,
         check process P at least once every N seconds
  -v, --verbose
         always output headers giving file names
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

With --follow (-f), tail defaults to following the file descriptor, which
means that even if a tail'ed file is renamed, tail will continue to track
its end.  This default behavior is not desirable when you really want to
track the actual name of the file, not the file descriptor (e.g., log
rotation).  Use --follow=name in that case.  That causes tail to track the
named file in a way that accommodates renaming, removal and creation.
~%~?" *invocation-name* *help-header* '("tail")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info
   "tail" "Paul Rubin, David MacKenzie, Ian Lance Taylor, and Jim Meyering"
   stream))


;;; Numbers

(defun %bad-value (what string &optional too-large)
  "Say that STRING is not a valid WHAT, and give up."
  (declare (type simple-string what)
           (type string string))
  (diag "invalid ~a: ~a~:[~;: Value too large for defined data type~]"
        what (quote-arg string) too-large)
  (throw 'tail-exit 1))

(defun %size (string suffixes what)
  "Return the size that STRING spells with SUFFIXES, at most +LARGEST-COUNT+.
WHAT names the value in the diagnostic for a bad one."
  (declare (type string string)
           (type simple-string suffixes what))
  (or (parse-count string suffixes)
      ;; A negative number is told apart from one that is no number.
      (%bad-value what string
                  (and (eql (position #\- string) 0)
                       (parse-count (subseq string 1) suffixes)
                       t))))

(defun %count-option (config value lines)
  "Apply -n or -c with the argument VALUE, which may start with '+' or '-'."
  (declare (type tail-config config)
           (type string value))
  (with-cstrings (value)
    (let ((first (if (plusp (length value)) (char value 0) #\Space)))
      (when (char= first #\+)
        (setf (tail-config-from-start config) t))
      (setf (tail-config-lines config) lines
            (tail-config-count config)
            (%size (if (char= first #\-) (subseq value 1) value)
                   "bkKmMGTPEZYRQ"
                   (if lines "number of lines" "number of bytes"))))))

(defun %seconds (string)
  "Return the number of seconds that STRING spells."
  (declare (type string string))
  ;; The number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (number used) (cl-strtod string)
    (unless (and (plusp used) (= used (length string)) (>= number 0d0))
      (%bad-value "number of seconds" string))
    number))

(defun %pid (string)
  "Return the process id that STRING spells."
  (declare (type string string))
  ;; The parsed number may be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (string)
    (if (and (plusp (length string)) (char= (char string 0) #\-))
        (%bad-value "PID" string)
        (multiple-value-bind (number problem) (parse-scaled-size string "")
          (cond ((member problem '(:invalid :invalid-suffix))
                 (%bad-value "PID" string))
                ((or problem (> (the unsigned-byte number) #x7fffffff))
                 (%bad-value "PID" string t))
                (t number))))))


;;; Options

(defun %follow-mode (value)
  "Return the way of following that VALUE, the argument of --follow, names."
  (if (null value)
      :descriptor
      (multiple-value-bind (mode problem)
          (argmatch value '(("descriptor" . :descriptor) ("name" . :name)))
        (when problem
          (program-usage-failure
           "~a" (argmatch-message problem value "--follow"
                                  '("descriptor" "name"))))
        mode)))

(defun %apply-flag (config flag)
  "Apply FLAG, an option that takes no argument."
  (declare (type tail-config config))
  (case flag
    (#\q (setf (tail-config-headers config) :never))
    (#\v (setf (tail-config-headers config) :always))
    (#\z (setf (tail-config-delim config) 0))
    (#\f (setf (tail-config-follow config) :descriptor))
    (#\F (setf (tail-config-follow config) :name
               (tail-config-retry config) t))
    (:retry (setf (tail-config-retry config) t))
    (:debug (setf (tail-config-debug config) t))
    (:disable-inotify (setf (tail-config-disable-inotify config) t))
    (:presume-pipe (setf *presume-input-pipe* t))))

(defun %apply-option (config key value)
  "Apply the option KEY with its argument VALUE to CONFIG."
  (case key
    (#\n (%count-option config value t))
    (#\c (%count-option config value nil))
    (#\s (setf (tail-config-sleep config) (%seconds value)))
    (:follow (setf (tail-config-follow config) (%follow-mode value)))
    (:max-unchanged
     (setf (tail-config-max-unchanged config)
           (%size value ""
                  "maximum number of unchanged stats between opens")))
    (:pid (push (%pid value) (tail-config-pids config)))
    ((#\q #\v #\z #\f #\F :retry :debug :disable-inotify :presume-pipe)
     (%apply-flag config key))
    (t (diag "option used in invalid context -- ~a" key)
       (throw 'tail-exit 1))))


