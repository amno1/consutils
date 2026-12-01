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

;;; A small getopt_long: bundled short options (-vET), long options with
;;; unique-prefix abbreviation (--number-n), `--' and a lone `-', and --
;;; unlike the other utilities in this collection -- options anywhere on
;;; the command line (`cat file -n'), as GNU getopt permutes arguments
;;; unless POSIXLY_CORRECT is set.  The diagnostics are glibc's.
;;;
;;; Besides the standard options there are three that GNU cat does not
;;; have: --implementation, --threads and --chunk-size.

;;; Code:

(in-package :cat)

(declaim (optimize (speed 3) (safety 1)))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED), key.  The order is the one in
  ;; cat.c; it shows in the "possibilities" of an ambiguous abbreviation.
  '(("number-nonblank"  nil       #\b)
    ("number"           nil       #\n)
    ("squeeze-blank"    nil       #\s)
    ("show-nonprinting" nil       #\v)
    ("show-ends"        nil       #\E)
    ("show-tabs"        nil       #\T)
    ("show-all"         nil       #\A)
    ("help"             nil       :help)
    ("version"          nil       :version)
    ("implementation"   :required :implementation)
    ("threads"          :required :threads)
    ("chunk-size"       :required :chunk-size)))

(defparameter *short-options* "AbeEnstTuv")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Concatenate FILE(s) to standard output.

With no FILE, or when FILE is -, read standard input.
  -A, --show-all           equivalent to -vET
  -b, --number-nonblank    number nonempty output lines, overrides -n
  -e                       equivalent to -vE
  -E, --show-ends          display $ or ^M$ at end of each line
  -n, --number             number all output lines
  -s, --squeeze-blank      suppress repeated empty output lines
  -t                       equivalent to -vT
  -T, --show-tabs          display TAB characters as ^I
  -u                       (ignored)
  -v, --show-nonprinting   use ^ and M- notation, except for LFD and TAB
      --help
         display this help and exit
      --version
         output version information and exit

Options that GNU cat does not have:
      --implementation=KIND   formatting kernel: auto, generic, avx2 or avx512
      --threads=N             worker threads for formatting a large regular
                              file (default: up to 4; 1 disables them)
      --chunk-size=BYTES      bytes per worker task (default 1048576)

Examples:
  cat f - g  Output f's contents, then standard input, then g's contents.
  cat        Copy standard input to standard output.
~%~?" *invocation-name* *help-header* '("cat")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "cat (CL consutils) ~a~%~a
Original coreutils version written by Torbjorn Granlund and
Richard M. Stallman.
" *version* *copyright-header*))

(defun %parse-integer-option (option string min max)
  (declare (type fixnum min max))
  (with-cstrings (string)
    (multiple-value-bind (n end) (parse-integer string :junk-allowed t)
      (declare (type fixnum end))
      (unless (and n
                   (loop for i of-type fixnum from end below (length string)
                         always (member (char string i)
                                        '(#\Space #\Tab #\Newline #\Return
                                          #\Page)))
                   (typep n 'fixnum)
                   (<= min n max))
        (usage-failure "invalid argument '~a' for '--~a' (expected ~d to ~d)"
                       string option min max))
      n)))

(defun %apply-option (config key value)
  (case key
    (#\A (setf (cat-config-show-nonprinting config) t
               (cat-config-show-ends config) t
               (cat-config-show-tabs config) t))
    (#\b (setf (cat-config-number config) t
               (cat-config-number-nonblank config) t))
    (#\e (setf (cat-config-show-nonprinting config) t
               (cat-config-show-ends config) t))
    (#\E (setf (cat-config-show-ends config) t))
    (#\n (setf (cat-config-number config) t))
    (#\s (setf (cat-config-squeeze-blank config) t))
    (#\t (setf (cat-config-show-nonprinting config) t
               (cat-config-show-tabs config) t))
    (#\T (setf (cat-config-show-tabs config) t))
    (#\u nil)
    (#\v (setf (cat-config-show-nonprinting config) t))
    (:implementation
     (setf (cat-config-implementation config)
           (cond ((string-equal value "auto") nil)
                 ((string-equal value "generic") :generic)
                 ((string-equal value "avx2") :avx2)
                 ((string-equal value "avx512") :avx512)
                 (t (usage-failure
                     "invalid argument '~a' for '--implementation'~%~
                                    Valid arguments are: auto, generic, avx2, ~
                      avx512"
                     value)))))
    (:threads
     (setf (cat-config-threads config)
           (%parse-integer-option "threads" value 1 +max-threads+)))
    (:chunk-size
     (setf (cat-config-chunk-size config)
           (%parse-integer-option "chunk-size" value +min-chunk-size+
                                  +max-chunk-size+)))))

(defun parse-cli-args (args)
  "Parse ARGS, the command line without the program name, into a
   CAT-CONFIG, and exit on a usage error.  At --help or --version parsing
   stops, and the config's action says which."
  (let ((config (make-cat-config)))
    (setf (cat-config-files config)
          (with-cli-args (args :long *long-options* :short *short-options*
                               :fail #'usage-failure :key key :value value)
            ((#\A #\b #\e #\E #\n #\s #\t #\T #\u #\v
              :implementation :threads :chunk-size)
             (%apply-option config key value))
            ((:help :version)
             (setf (cat-config-action config) key)
             (return-from parse-cli-args config))))
    config))

;;; cli-options.cl ends here
