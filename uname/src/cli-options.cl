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

;;; Option parsing for both uname and arch modes. Mirrors uname.c's
;;; decode_switches: no operands are accepted; -a/-A reset the mask to
;;; "all" and are the only trigger for the unknown -p/-i omission.

;;; Code:

(in-package :uname)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (uname-config (:copier nil))
  ;; :uname or :arch
  (mode :uname :type (member :uname :arch))
  ;; Set of field keywords (subset of +ALL-FIELDS+)
  (fields nil :type list)
  ;; Sticky T iff -a or -A was seen (models toprint == UINT_MAX)
  (all-p nil :type boolean)
  ;; Last of -a / -A wins for LABELED; -a clears it, -A sets it.
  (labeled nil :type boolean))

(defvar *program-name* "uname"
  "Name shown in usage/error messages, set from argv[0].")


;;; Help / version

(defvar *invocation-name* "uname"
  "argv[0] as typed, used in diagnostics, the usage line and the help hint.")

(defparameter *uname-options-help*
  "  -a, --all                print all information, in the following order,
except omit -p and -i if unknown
-A, --all-labeled        print all information, one labeled field per line,
except omit -p and -i if unknown
-s, --kernel-name        print the kernel name
-n, --nodename           print the network node hostname
-r, --kernel-release     print the kernel release
-v, --kernel-version     print the kernel version
-m, --machine            print the machine hardware name
-p, --processor          print the processor type (non-portable)
-i, --hardware-platform  print the hardware platform (non-portable)
-o, --operating-system   print the operating system
"
  "The lines of uname's help that describe the options arch does not have.")

(defun print-help (&key (stream *standard-output*) (mode :uname))
  (format stream "Usage: ~a [OPTION]...~%" *invocation-name*)
  (if (eq mode :arch)
      (format stream "Print machine architecture.~%~%")
      (format stream "Print certain system information.  ~
                      With no OPTION, same as -s.~%~%"))
  (when (eq mode :uname)
    (write-string *uname-options-help* stream))
  (format stream "      --help               display this help and exit
--version            output version information and exit
~%~?" *help-header* (list (if (eq mode :arch) "arch" "uname"))))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "~a (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie.
" *program-name* *version* *copyright-header*))

(defun print-help-and-quit (format-string &rest args)
  ;; error() names the program; getopt's own complaints carry argv[0] as typed
  (with-cstrings (format-string)
    (let ((prefix (if (eql 0 (search "extra operand" format-string))
                      *program-name*
                      *invocation-name*)))
      (apply #'usage-fail prefix *invocation-name* 1 format-string args))))


;;; Parsing helpers

(defun add-field (config field)
  (pushnew field (uname-config-fields config) :test #'eq))

(defun set-all-fields (config labeled)
  "Model -a (LABELED = NIL) or -A (LABELED = T)."
  (setf (uname-config-fields config)  (copy-list +all-fields+)
        (uname-config-all-p config)   t
        (uname-config-labeled config) labeled))

(defparameter *uname-long-options*
  '(("all" #\a)
    ("all-labeled" #\A)
    ("kernel-name" #\s)
    ("sysname" #\s)
    ("nodename" #\n)
    ("kernel-release" #\r)
    ("release" #\r)
    ("kernel-version" #\v)
    ("machine" #\m)
    ("processor" #\p)
    ("hardware-platform" #\i)
    ("operating-system" #\o)
    ("help" :help)
    ("version" :version))
  "uname.c's longopts, in its order (which shows in ambiguity messages).")

(declaim (inline %print-and-exit))
(defun %print-and-exit (key mode)
  "Print the help of MODE or the version, as KEY says, and exit."
  (if (eq key :help)
      (print-help :mode mode)
      (print-version))
  (sb-ext:exit :code 0 :abort t))

;;; Arch mode: only --help / --version, nothing else.

(defun parse-arch-cli (argv)
  (multiple-value-bind (operands terminal)
      (parse-standard-args argv #'print-help-and-quit)
    (when terminal
      (%print-and-exit terminal :arch))
    (when operands
      (print-help-and-quit "extra operand '~a'" (first operands)))
    (make-uname-config :mode :arch :fields '(:machine))))

;;; Uname mode

(defun %apply-option (config key)
  "Record in CONFIG what the option KEY asks for."
  (case key
    (#\a (set-all-fields config nil))
    (#\A (set-all-fields config t))
    (#\s (add-field config :sysname))
    (#\n (add-field config :nodename))
    (#\r (add-field config :release))
    (#\v (add-field config :version))
    (#\m (add-field config :machine))
    (#\p (add-field config :processor))
    (#\i (add-field config :hardware-platform))
    (#\o (add-field config :operating-system))
    (t (%print-and-exit key :uname))))

(defun parse-uname-cli (argv)
  (let* ((config (make-uname-config :mode :uname))
         (operands (with-cli-args (argv :long *uname-long-options*
                                        :short "aAsnrvmpio"
                                        :diag-long-arg-p t
                                        :fail #'print-help-and-quit
                                        :key key)
                     (t (%apply-option config key)))))
    (when operands
      (print-help-and-quit "extra operand '~a'" (first operands)))
    config))

(defun parse-cli-args (argv &key (mode :uname))
  "Parse command-line arguments ARGV (excluding argv[0]) for the given
MODE.  Returns a populated UNAME-CONFIG.  Exits on error."
  (ecase mode
    (:arch  (parse-arch-cli argv))
    (:uname (parse-uname-cli argv))))

;;; cli-options.cl ends here
