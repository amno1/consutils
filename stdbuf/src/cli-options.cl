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

;;; Option parsing for stdbuf: -i/--input, -o/--output, -e/--error,
;;; --help, --version, `--' termination, and stopping at first COMMAND operand.

;;; Code:

(in-package :stdbuf)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (stdbuf-config (:copier nil))
  (action :run :type (member :run :help :version))
  (input-mode nil)
  (output-mode nil)
  (error-mode nil)
  (command nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("input" t #\i)
    ("output" t #\o)
    ("error" t #\e)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a OPTION... COMMAND
Run COMMAND, with modified buffering operations for its standard streams.

Mandatory arguments to long options are mandatory for short options too.
  -i, --input=MODE   adjust standard input stream buffering
  -o, --output=MODE  adjust standard output stream buffering
  -e, --error=MODE   adjust standard error stream buffering
      --help
         display this help and exit
      --version
         output version information and exit

If MODE is 'L' the corresponding stream will be line buffered.
This option is invalid with standard input.

If MODE is '0' the corresponding stream will be unbuffered.

Otherwise MODE is a number which may be followed by one of the following:
KB 1000, K 1024, MB 1000*1000, M 1024*1024, and so on for G,T,P,E,Z,Y,R,Q.
Binary prefixes can be used, too: KiB=K, MiB=M, and so on.
In this case the corresponding stream will be fully buffered with the buffer
size set to MODE bytes.

NOTE: If COMMAND adjusts the buffering of its standard streams ('tee' does
for example) then that will override corresponding changes by 'stdbuf'.
Also some filters (like 'dd' and 'cat' etc.) don't use streams for I/O,
and are thus unaffected by 'stdbuf' settings.

Exit status:
  125  if the stdbuf command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* *help-header* '("stdbuf")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "stdbuf (CL consutils) ~a~%~a
Original coreutils version written by Padraig Brady.
" *version* *copyright-header*))

(defun %try-help ()
  (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                             *invocation-name*)))

(defun getopt-failure (control &rest args)
  (let ((msg (with-output-to-string (out)
               (write-string *invocation-name* out)
               (write-string ": " out)
               (apply #'format out control args)
               (write-char #\Newline out))))
    (write-string-fd 2 msg))
  (%try-help)
  (sb-ext:exit :code +exit-canceled+ :abort t))

(defun usage-error (control &rest args)
  (apply #'diag control args)
  (%try-help)
  (sb-ext:exit :code +exit-canceled+ :abort t))

(defun %strip-leading-spaces (str)
  (with-cstrings (str)
    (let ((i 0)
          (len (length str)))
      (loop while (and (< i len) (c-isspace-p (char str i)))
            do (incf i))
      (if (zerop i) str (subseq str i)))))

(defun %apply-stream-option (config short-char raw-arg)
  (let ((optarg (%strip-leading-spaces raw-arg)))
    (when (and (char= short-char #\i)
               (plusp (length optarg))
               (char= (char optarg 0) #\L))
      (usage-error "line buffering standard input is meaningless"))
    (let ((mode
            (if (string= optarg "L")
                :L
                (multiple-value-bind (sz err) (parse-size optarg)
                  (when err
                    (ecase err
                      (:invalid
                       (diag "invalid -~c argument ~a"
                             short-char (quote-arg optarg)))
                      (:invalid-suffix
                       (diag "invalid suffix in -~c argument ~a"
                             short-char (quote-arg optarg)))
                      (:overflow
                       (diag "-~c argument ~a too large"
                             short-char (quote-arg optarg))))
                    (sb-ext:exit :code +exit-canceled+ :abort t))
                  sz))))
      (ecase short-char
        (#\i (setf (stdbuf-config-input-mode config) mode))
        (#\o (setf (stdbuf-config-output-mode config) mode))
        (#\e (setf (stdbuf-config-error-mode config) mode))))))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a STDBUF-CONFIG. Exits 125 on option/mode
error."
  (let* ((config (make-stdbuf-config))
         (rest-args
           (with-cli-args (args :long *long-options*
                                :short "+i:o:e:"
                                :fail #'getopt-failure
                                :key key
                                :value value)
             ((#\i #\o #\e)
              (%apply-stream-option config key value))
             (:help
              (setf (stdbuf-config-action config) :help)
              (return-from parse-cli-args config))
             (:version
              (setf (stdbuf-config-action config) :version)
              (return-from parse-cli-args config)))))
    (when (null rest-args)
      (usage-error "missing operand"))
    (unless (or (stdbuf-config-input-mode config)
                (stdbuf-config-output-mode config)
                (stdbuf-config-error-mode config))
      (usage-error "you must specify a buffering mode option"))
    (setf (stdbuf-config-command config) rest-args)
    config))

;;; cli-options.cl ends here
