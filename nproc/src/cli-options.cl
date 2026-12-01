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

;;; getopt_long with an empty optstring: only the long options --all,
;;; --ignore=N, --help and --version, abbreviations allowed, arguments
;;; permuted.  Usage errors exit 1.

;;; Code:

(in-package :nproc)

(declaim (optimize (speed 3) (safety 1)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (nproc-config (:copier nil))
    (mode :current-overridable)
    (ignore 0 :type (unsigned-byte 64))))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("all" nil :all)
    ("ignore" :required :ignore)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...
Print the number of processing units available to the current process,
which may be less than the number of online processors.
If the 'OMP_NUM_THREADS' or 'OMP_THREAD_LIMIT' environment variables are set,
then they will determine the minimum and maximum returned value respectively.

      --all
         print the number of installed processors,
         disregarding any OpenMP environment variables, or CPU quotas.
      --ignore=N
         if possible, exclude N processing units.
         The result is guaranteed to be at least 1.
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("nproc")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "nproc (CL consutils) ~a~%~a
Original coreutils version written by Giuseppe Scrivano.
" *version* *copyright-header*))

(defun %parse-ignore (string)
  "xnumtoumax(STRING, 10, 0, ULONG_MAX, ...) with XTOINT_MAX_QUIET: a
   decimal number (leading white space and + allowed); too large is clamped."
  (with-cstrings (string)
    (let* ((n (length string))
           (i (or (position-if-not #'c-isspace-p string) n))
           (i (if (and (< i n) (char= (char string i) #\+)) (1+ i) i)))
      (if (and (< i n) (every #'digit-char-p (subseq string i)))
          (clamp-ulong (parse-integer string :start i))
          (progn (diag "invalid number: ~a" (quote-arg string))
                 (sb-ext:exit :code 1 :abort t))))))

(defun parse-cli-args (args)
  "Parse ARGS (the command line without the program name).  Exits on error."
  (let* ((config (make-nproc-config))
         (operands
           (with-cli-args (args :long *long-options* :prefix *invocation-name*
                                :value value)
             (:all (setf (nproc-config-mode config) :all))
             (:ignore (setf (nproc-config-ignore config) (%parse-ignore value)))
             (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
             (:version (print-version) (finish-output)
                       (sb-ext:exit :code 0 :abort t)))))
    (when operands
      (diag "extra operand ~a" (quote-arg (first operands)))
      (usage-failure-quiet))
    config))

(defun usage-failure-quiet ()
  "The try-help line after a diagnostic already printed; exit 1."
  (format *error-output* "Try '~a --help' for more information.~%"
          *invocation-name*)
  (finish-output *error-output*)
  (sb-ext:exit :code 1 :abort t))

;;; cli-options.cl ends here
