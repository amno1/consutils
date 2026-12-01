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

;;; Option parsing for env: getopt_long with "+", -S/--split-string expansion,
;;; signal options (--default-signal, --ignore-signal, --block-signal,
;;; --list-signal-handling), --quoting-style, --env0-from, and shebang
;;; whitespace detection. Usage errors exit 125 (+EXIT-CANCELED+).

;;; Code:

(in-package :env)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (env-config (:copier nil))
  (argv0 nil :type (or null string))
  (ignore-environment nil :type boolean)
  (env0-from nil :type (or null string))
  (null-terminate nil :type boolean)
  (unset-vars nil :type list)
  (chdir nil :type (or null string))
  (quoting-style nil)
  (signal-modes (make-array (1+ +signum-bound+) :initial-element nil)
                :type simple-vector)
  (block-signals (make-array (1+ +signum-bound+) :initial-element nil)
                 :type simple-vector)
  (unblock-signals (make-array (1+ +signum-bound+) :initial-element nil)
                   :type simple-vector)
  (sig-mask-changed nil :type boolean)
  (list-signal-handling nil :type boolean)
  (debug nil :type boolean)
  (assignments nil :type list)
  (command nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("argv0" :required #\a)
    ("ignore-environment" nil #\i)
    ("env0-from" :required :env0-from)
    ("null" nil #\0)
    ("unset" :required #\u)
    ("chdir" :required #\C)
    ("default-signal" :optional :default-signal)
    ("ignore-signal" :optional :ignore-signal)
    ("block-signal" :optional :block-signal)
    ("list-signal-handling" nil :list-signal-handling)
    ("debug" nil #\v)
    ("quoting-style" :required :quoting-style)
    ("split-string" :required #\S)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [-] [NAME=VALUE]... [COMMAND [ARG]...]
Set each NAME to VALUE in the environment and run COMMAND.

Mandatory arguments to long options are mandatory for short options too.
  -a, --argv0=ARG
         pass ARG as the zeroth argument of COMMAND
  -i, --ignore-environment
         start with an empty environment
      --env0-from=FILE
         read NUL-delimited environment entries from FILE
  -0, --null
         end each output line with NUL, not newline
  -u, --unset=NAME
         remove variable from the environment
  -C, --chdir=DIR
         change working directory to DIR
      --quoting-style=WORD
         use quoting style WORD for names and values:
           literal, locale, shell, shell-always,
           shell-escape, shell-escape-always, c, escape
  -S, --split-string=S
         process and split S into separate arguments;
         used to pass multiple arguments on shebang lines
      --block-signal[=SIG]
         block delivery of SIG signal(s) to COMMAND
      --default-signal[=SIG]
         reset handling of SIG signal(s) to the default
      --ignore-signal[=SIG]
         set handling of SIG signal(s) to do nothing
      --list-signal-handling
         list non default signal handling to standard error
  -v, --debug
         print verbose information for each processing step
      --help
         display this help and exit
      --version
         output version information and exit

A mere - implies -i.  If no COMMAND, print the resulting environment.

SIG may be a signal name like 'PIPE', or a signal number like '13'.
Without SIG, all known signals are included.  Multiple signals can be
comma-separated.  An empty SIG argument is a no-op.

Exit status:
  125  if the env command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* *help-header* '("env")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "env"
                      "Richard Mlynarik, David MacKenzie, and
Assaf Gordon"
                      stream))

;; TODO: don't we already have something similar elsewhere?
(declaim (inline error-usage))
(defun error-usage (control &rest args)
  (apply #'usage-fail *program-name* *invocation-name* +exit-canceled+ control
         args))

;; TODO: don't we have some similar split string function elsewhere?
(defun %split-commas (str)
  (with-cstrings (str)
    (let ((res nil)
          (len (length str))
          (i 0))
      (loop while (< i len)
            do (loop while (and (< i len) (char= (char str i) #\,)) do (incf i))
               (when (< i len)
                 (let ((end (position #\, str :start i)))
                   (if end
                       (progn (push (subseq str i end) res) (setf i end))
                       (progn (push (subseq str i) res) (setf i len))))))
      (nreverse res))))

(defun %parse-signal-action (config arg default-p)
  (declare (type (or null string) arg))
  (let ((modes (env-config-signal-modes config)))
    (declare (type simple-vector modes))
    (if (null arg)
        (loop for i from 1 to +signum-bound+
              do (setf (aref modes i)
                       (if default-p :default-noerr :ignore-noerr)))
        (dolist (tok (%split-commas arg))
          (let ((sig (parse-signal-spec tok)))
            (unless sig
              (error-usage "~a: invalid signal" (quote-arg tok)))
            (setf (aref modes sig) (if default-p :default :ignore)))))))

(defun %check-blockable (sig)
  "Exit, as env does, if no signal set takes SIG."
  (declare (type fixnum sig))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((set (array (sb-alien:unsigned 64) 16)))
    (let ((sap (sb-alien:alien-sap set)))
      (%sigemptyset sap)
      (clear-errno)
      (unless (zerop (%sigaddset sap sig))
        (diag-errno (errno) "failed to block signal ~d" sig)
        (sb-ext:exit :code +exit-canceled+ :abort t)))))

(defun %parse-block-signal (config arg block-p)
  (declare (type (or null string) arg))
  (let ((bset (env-config-block-signals config))
        (uset (env-config-unblock-signals config)))
    (declare (type simple-vector bset uset))
    (cond
      ((null arg)
       (loop for i from 1 to +signum-bound+
             unless (or (= i 32) (= i 33))
             do (setf (aref bset i) block-p
                      (aref uset i) (not block-p))))
      ((not (env-config-sig-mask-changed config))
       (fill bset nil)
       (fill uset nil)))
    (setf (env-config-sig-mask-changed config) t)
    (when arg
      (dolist (tok (%split-commas arg))
        (let ((sig (parse-signal-spec tok)))
          (unless sig
            (error-usage "~a: invalid signal" (quote-arg tok)))
          (when block-p
            (%check-blockable sig))
          (if block-p
              (setf (aref bset sig) t (aref uset sig) nil)
              (setf (aref uset sig) t (aref bset sig) nil)))))))

(defun %style-argument (string)
  (multiple-value-bind (style problem) (match-quoting-style string)
    (if problem
        ;; GNU's argmatch exits 1, not with the status of other usage errors.
        (usage-fail *program-name* *invocation-name* 1 "~a"
                    (argmatch-message problem string "--quoting-style"
                                      (mapcar #'car *quoting-styles*)))
        style)))

(defun %invalid-short-option (c)
  "Exit because -C, a character, is no option."
  (cond
    ((or (c-isspace-p c) (member (char-code c) '(11 12)))
     (diag "invalid option -- ~a" (quote-arg (string c)))
     (diag "use -[v]S to pass options in shebang lines")
     (try-help-and-exit +exit-canceled+))
    (t
     (usage-fail *invocation-name* *invocation-name* +exit-canceled+
                 "invalid option -- '~a'" c))))

(defun %apply-split-string (value splice)
  "Put the arguments that -S VALUE splits into in front, through SPLICE."
  (declare (type function splice))
  (let ((split (split-env-string value)))
    (when (and *dev-debug* split)
      (vmsg "split -S:  ~a~%" (quote-arg value))
      (vmsg " into:     ~a~%" (quote-arg (first split)))
      (dolist (s (rest split))
        (vmsg "     &     ~a~%" (quote-arg s))))
    (funcall splice split)))

(defun %apply-signal-option (config key value)
  "Record in CONFIG the signal option KEY with VALUE."
  (case key
    (:default-signal (%parse-signal-action config value t)
                     (%parse-block-signal config value nil))
    (:ignore-signal (%parse-signal-action config value nil))
    (:block-signal (%parse-block-signal config value t))
    (:list-signal-handling
     (setf (env-config-list-signal-handling config) t))))

(defun %apply-option (config key value splice)
  "Record in CONFIG the option KEY with VALUE."
  (case key
    (#\a (setf (env-config-argv0 config) value))
    (#\i (setf (env-config-ignore-environment config) t))
    (:env0-from (setf (env-config-env0-from config) value))
    (#\0 (setf (env-config-null-terminate config) t
               (env-config-quoting-style config) :literal))
    ;; newest first until the end of PARSE-CLI-ARGS
    (#\u (push value (env-config-unset-vars config)))
    (#\C (setf (env-config-chdir config) value))
    (#\v (setf (env-config-debug config) t
               *dev-debug* t))
    (:quoting-style
     (setf (env-config-quoting-style config) (%style-argument value)))
    (#\S (%apply-split-string value splice))
    (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
    (:version (print-version) (finish-output)
              (sb-ext:exit :code 0 :abort t))
    (t (%apply-signal-option config key value))))

(defun %take-operands (config operands)
  "Sort OPERANDS into a leading -, assignments and the command of CONFIG."
  (when (and operands (string= (cstr (first operands)) "-"))
    (setf (env-config-ignore-environment config) t)
    (pop operands))
  (loop while (and operands (find #\= (the string (first operands))))
        collect (pop operands) into assignments
        finally (setf (env-config-assignments config) assignments
                      (env-config-command config) operands)))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) for env. Exits 125 on usage/syntax error."
  (let ((config (make-env-config)))
    (setf *dev-debug* nil)
    (%take-operands
     config
     (with-cli-args (args :long *long-options*
                          :short "+a:C:S:u:iv0"
                          :prefix *invocation-name*
                          :exit-code +exit-canceled+
                          :diag-long-arg-p t
                          :on-invalid-short #'%invalid-short-option
                          :key key
                          :value value
                          :splice splice)
       ((#\a #\i #\0 #\u #\C #\v #\S
         :env0-from :quoting-style :default-signal :ignore-signal
         :block-signal :list-signal-handling :help :version)
        (%apply-option config key value splice))))
    (setf (env-config-unset-vars config)
          (nreverse (env-config-unset-vars config)))
    config))
;;; cli-options.cl ends here
