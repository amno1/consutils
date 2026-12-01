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

;;; Option parsing for seq: -f/--format, -s/--separator, -w/--equal-width,
;;; --help, --version, `--' termination, and stopping at negative numeric args.

;;; Code:

(in-package :seq)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (seq-config (:copier nil))
  (action :seq :type (member :seq :help :version))
  (equal-width-p nil :type boolean)
  (format-str nil :type (or null string))
  (separator (string #\Newline) :type string)
  (operands nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("equal-width" nil :equal-width)
    ("format" t :format)
    ("separator" t :separator)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... LAST
  or:  ~a [OPTION]... FIRST LAST
  or:  ~a [OPTION]... FIRST INCREMENT LAST
Print numbers from FIRST to LAST, in steps of INCREMENT.

Mandatory arguments to long options are mandatory for short options too.
  -f, --format=FORMAT
         use printf style floating-point FORMAT
  -s, --separator=STRING
         use STRING to separate numbers (default: \\n)
  -w, --equal-width
         equalize width by padding with leading zeroes
      --help
         display this help and exit
      --version
         output version information and exit

If FIRST or INCREMENT is omitted, it defaults to 1.  That is, an
omitted INCREMENT defaults to 1 even when LAST is smaller than FIRST.
The sequence of numbers ends when the sum of the current number and
INCREMENT would become greater than LAST.
FIRST, INCREMENT, and LAST are interpreted as floating point values.
INCREMENT is usually positive if FIRST is smaller than LAST, and
INCREMENT is usually negative if FIRST is greater than LAST.
INCREMENT must not be 0; none of FIRST, INCREMENT and LAST may be NaN.
FORMAT must be suitable for printing one argument of type 'double';
it defaults to %.PRECf if FIRST, INCREMENT, and LAST are all fixed point
decimal numbers with maximum precision PREC, and to %g otherwise.
~%~?" *invocation-name* *invocation-name* *invocation-name* *help-header* '("seq")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "seq (CL consutils) ~a~%~a
Original coreutils version written by Ulrich Drepper.
" *version* *copyright-header*))

(defun operand-failure (control &rest args)
  (apply #'diag control args)
  (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                             *invocation-name*))
  (sb-ext:exit :code +exit-failure+ :abort t))

(defun %negative-number-arg-p (arg)
  (with-cstrings (arg)
    (and (>= (length arg) 2)
         (char= (char arg 0) #\-)
         (let ((c1 (char arg 1)))
           (or (char= c1 #\.) (c-isdigit-p c1))))))

(defun parse-cli-args (args)
  (declare (type list args))
  "Parse ARGS (without argv[0]) into a SEQ-CONFIG. Exits 1 on invalid usage."
  (let* ((config (make-seq-config))
         (operands
           (with-cli-args (args :long *long-options*
                                :short "+f:s:w"
                                :prefix *invocation-name*
                                :exit-code +exit-failure+
                                :before-arg (lambda (arg)
                                              (when (%negative-number-arg-p arg)
                                                :stop))
                                :value value)
             ((#\w :equal-width) (setf (seq-config-equal-width-p config) t))
             ((#\f :format) (setf (seq-config-format-str config) value))
             ((#\s :separator) (setf (seq-config-separator config) value))
             (:help (setf (seq-config-action config) :help)
                    (return-from parse-cli-args config))
             (:version (setf (seq-config-action config) :version)
                       (return-from parse-cli-args config)))))
    (let ((n (length operands)))
      (when (< n 1)
        (operand-failure "missing operand"))
      (when (> n 3)
        (operand-failure "extra operand ~a" (quote-arg (fourth operands)))))
    (when (seq-config-format-str config)
      (setf (seq-config-format-str config)
            (validate-format (seq-config-format-str config))))
    (when (and (seq-config-format-str config)
               (seq-config-equal-width-p config))
      (operand-failure
       "format string may not be specified when printing equal width strings"))
    (setf (seq-config-operands config) operands)
    config))

;;; cli-options.cl ends here
