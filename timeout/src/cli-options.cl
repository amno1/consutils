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

;;; Option parsing for timeout: +fk:ps:v, long options, DURATION, COMMAND
;;; [ARG]...

;;; Code:

(in-package #:timeout.driver)

(declaim (optimize (speed 3) (safety 1)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (timeout-config (:copier nil))
    (action :run :type (member :run :help :version :error))
    (foreground-p nil :type boolean)
    (kill-after 0.0d0 :type double-float)
    (preserve-status-p nil :type boolean)
    (term-signal sb-posix:sigterm :type integer)
    (verbose-p nil :type boolean)
    (duration 0.0d0 :type double-float)
    (command nil :type list)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("foreground" nil :foreground)
    ("kill-after" t :kill-after)
    ("preserve-status" nil :preserve-status)
    ("signal" t :signal)
    ("verbose" nil :verbose)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... DURATION COMMAND [ARG]...
Start COMMAND, and kill it if still running after DURATION.

Mandatory arguments to long options are mandatory for short options too.
  -f, --foreground
         when not running timeout directly from a shell prompt,
         allow COMMAND to read from the TTY and get TTY signals;
         in this mode, children of COMMAND will not be timed out
  -k, --kill-after=DURATION
         also send a KILL signal if COMMAND is still running
         this long after the initial signal was sent
  -p, --preserve-status
         exit with the same status as COMMAND,
         even when the command times out
  -s, --signal=SIGNAL
         specify the signal to be sent on timeout;
         SIGNAL may be a name like 'HUP' or a number;
         see 'kill -l' for a list of signals
  -v, --verbose
         diagnose to standard error any signal sent upon timeout
      --help
         display this help and exit
      --version
         output version information and exit

DURATION is a floating point number with an optional suffix:
's' for seconds (the default), 'm' for minutes, 'h' for hours or 'd' for days.
A duration of 0 disables the associated timeout.

Upon timeout, send the TERM signal to COMMAND, if no other SIGNAL specified.
The TERM signal kills any process that does not block or catch that signal.
It may be necessary to use the KILL signal, since this signal can't be caught.

Exit status:
  124  if COMMAND times out, and --preserve-status is not specified
  125  if the timeout command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  137  if COMMAND (or timeout itself) is sent the KILL (9) signal (128+9)
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* *help-header* '("timeout")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "timeout" "Padraig Brady" stream))

(defun %fail-config (config &optional control &rest args)
  (when control
    (apply #'diag control args))
  (write-try-help *invocation-name* *error-output*)
  (setf (timeout-config-action config) :error)
  config)

(defun %set-operands (config operands)
  "Store the duration and the command that OPERANDS give in CONFIG, and return
it.  CONFIG is marked as failed if they are not valid."
  ;; The duration is a double float.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (< (length operands) 2)
      (%fail-config config)
      (let ((dur (parse-duration (first operands))))
        (cond
          (dur
           (setf (timeout-config-duration config) dur
                 (timeout-config-command config) (rest operands))
           config)
          (t
           (%fail-config config "invalid time interval ~a"
                         (quote-arg (first operands))))))))

(defun %report-option-error (control args)
  "Print the message that CONTROL and ARGS make for a bad option."
  (format *error-output* "~a: " *invocation-name*)
  (apply #'format *error-output* control args)
  (terpri *error-output*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into
 TIMEOUT-CONFIG matching getopt_long(..., \"+fk:ps:v\")."
  (declare (type list args)
           ;; RETURN-FROM leaves through the option handler's closure.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((config (make-timeout-config))
         (rest-args
           (with-cli-args (args :long *long-options*
                                :short "+fk:ps:v"
                                :fail (lambda (control &rest fargs)
                                        (%report-option-error control fargs)
                                        (return-from parse-cli-args
                                          (%fail-config config)))
                                :diag-long-arg-p t
                                :value value)
             ((#\f :foreground)
              (setf (timeout-config-foreground-p config) t))
             ((#\p :preserve-status)
              (setf (timeout-config-preserve-status-p config) t))
             ((#\v :verbose)
              (setf (timeout-config-verbose-p config) t))
             ((#\k :kill-after)
              (let ((d (parse-duration value)))
                (unless d
                  (return-from parse-cli-args
                    (%fail-config config "invalid time interval ~a"
                                  (quote-arg value))))
                (setf (timeout-config-kill-after config) d)))
             ((#\s :signal)
              (let ((sig (operand-to-sig value)))
                (unless sig
                  (return-from parse-cli-args (%fail-config config)))
                (setf (timeout-config-term-signal config) sig)))
             (:help
              (setf (timeout-config-action config) :help)
              (return-from parse-cli-args config))
             (:version
              (setf (timeout-config-action config) :version)
              (return-from parse-cli-args config)))))
    (%set-operands config rest-args)))

;;; cli-options.cl ends here
