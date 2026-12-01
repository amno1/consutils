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

;;; A small getopt_long, as in the cat port: bundled short options, long
;;; options with unique-prefix abbreviation, `--', options anywhere on
;;; the command line (unless POSIXLY_CORRECT), glibc's diagnostics.
;;; --output-error takes its argument only as --output-error=MODE.
;;;
;;; One extension: --method=auto|splice|read-write chooses the copy loop.

;;; Code:

(in-package :tee)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (tee-config (:copier nil))
  (files nil :type list)
  (append nil :type boolean)
  (ignore-interrupts nil :type boolean)
  (output-error :sigpipe)    ; :SIGPIPE or a policy keyword
  (method nil))              ; NIL (auto), :SPLICE or :READ-WRITE

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("append"            nil       #\a)
    ("ignore-interrupts" nil       #\i)
    ("output-error"      :optional #\p)
    ("help"              nil       :help)
    ("version"           nil       :version)
    ("method"            :required :method)))

(defparameter *short-options* "aip")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Copy standard input to each FILE, and also to standard output.

  -a, --append
         append to the given FILEs, do not overwrite
  -i, --ignore-interrupts
         ignore interrupt signals
  -p
         operate in a more appropriate MODE with pipes
      --output-error[=MODE]
         set behavior on write error.  See MODE below
      --help
         display this help and exit
      --version
         output version information and exit

MODE determines behavior with write errors on the outputs:
  warn           diagnose errors writing to any output
  warn-nopipe    diagnose errors writing to any output not a pipe
  exit           exit on error writing to any output
  exit-nopipe    exit on error writing to any output not a pipe
The default MODE for the -p option is 'warn-nopipe'.
With \"nopipe\" MODEs, exit immediately if all outputs become broken pipes.
The default operation when --output-error is not specified, is to
exit immediately on error writing to a pipe, and diagnose errors
writing to non pipe outputs.

Option that GNU tee does not have:
      --method=KIND   copy loop: auto, splice or read-write
~%~?" *invocation-name* *help-header* '("tee")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "tee"
                      "Mike Parker, Richard M. Stallman, and
David MacKenzie"
                      stream))

(defun %output-error-argument (string)
  (multiple-value-bind (policy problem) (match-output-error string)
    (case problem
      ((nil) policy)
      (t
       (usage-failure
        "~a argument ~a for '--output-error'~%~
         Valid arguments are:~{~%  - '~a'~}"
        (if (eq problem :ambiguous)
            "ambiguous"
            "invalid")
        (quote-arg string) (mapcar #'car *output-errors*))))))

(defun %apply-option (config key value)
  (case key
    (#\a (setf (tee-config-append config) t))
    (#\i (setf (tee-config-ignore-interrupts config) t))
    (#\p (setf (tee-config-output-error config)
               (if value (%output-error-argument value) :warn-nopipe)))
    (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
    (:version (print-version) (finish-output) (sb-ext:exit :code 0 :abort t))
    (:method
     (setf (tee-config-method config)
           (cond ((string-equal value "auto") nil)
                 ((string-equal value "splice") :splice)
                 ((string-equal value "read-write") :read-write)
                 (t
                  (usage-failure
                   "invalid argument ~a for '--method'~%~
                    Valid arguments are: auto, splice, read-write"
                   (quote-arg value))))))))

(defun parse-cli-args (args)
  "Parse ARGS, the command line without the program name, into a
   TEE-CONFIG.  Acts on --help and --version, exits on a usage error."
  (declare (type list args))
  (let ((config (make-tee-config)))
    (setf (tee-config-files config)
          (with-cli-args (args :long *long-options*
                               :short *short-options*
                               :fail #'usage-failure
                               :diag-long-arg-p t
                               :key key
                               :value value)
            ((#\a #\i #\p :help :version :method)
             (%apply-option config key value))))
    config))

;;; cli-options.cl ends here
