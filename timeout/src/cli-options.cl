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

(in-package :timeout)

(declaim (optimize (speed 3) (safety 1)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (timeout-config (:copier nil))
    (action :run :type (member :run :help :version))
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

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "timeout (CL consutils) ~a~%~a
Original coreutils version written by Padraig Brady.
"
          *version* *copyright-header*))

(defun %try-help ()
  (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                             *invocation-name*))
  (sb-ext:exit :code +exit-canceled+ :abort t))

(defun getopt-failure (control &rest args)
  (let ((msg (with-output-to-string (out)
               (write-string *invocation-name* out)
               (write-string ": " out)
               (apply #'format out control args)
               (write-char #\Newline out))))
    (write-string-fd 2 msg))
  (%try-help))

(defun %parse-duration-or-fail (str)
  (let ((d (parse-duration str)))
    (unless d
      (diag "invalid time interval ~a" (quote-arg str))
      (%try-help))
    d))

(defun parse-cli-args (args)
  (declare (type list args))
  "Parse ARGS (without argv[0]) into
 TIMEOUT-CONFIG matching getopt_long(..., \"+fk:ps:v\")."
  (let* ((config (make-timeout-config))
         (rest-args
           (with-cli-args (args :long *long-options*
                                :short "+fk:ps:v"
                                :fail #'getopt-failure
                                :value value)
             ((#\f :foreground)
              (setf (timeout-config-foreground-p config) t))
             ((#\p :preserve-status)
              (setf (timeout-config-preserve-status-p config) t))
             ((#\v :verbose)
              (setf (timeout-config-verbose-p config) t))
             ((#\k :kill-after)
              (setf (timeout-config-kill-after config) (%parse-duration-or-fail
                                                        value)))
             ((#\s :signal)
              (let ((sig (operand-to-sig value)))
                (unless sig (%try-help))
                (setf (timeout-config-term-signal config) sig)))
             (:help
              (setf (timeout-config-action config) :help)
              (return-from parse-cli-args config))
             (:version
              (setf (timeout-config-action config) :version)
              (return-from parse-cli-args config)))))
    (when (< (length rest-args) 2)
      (%try-help))
    (setf (timeout-config-duration config) (%parse-duration-or-fail
                                            (first rest-args))
          (timeout-config-command config) (rest rest-args))
    config))

;;; cli-options.cl ends here
