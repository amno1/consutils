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

;;; The first pass of option parsing for stty.  It mimics
;;; getopt_long(..., "-agF:", longopts) with opterr=0, and keeps NULL
;;; placeholders in the slots of the settings.

;;; Code:

(in-package #:stty.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (stty-config (:copier nil))
  (action :run :type (member :run :help :version))
  (output-type :changed :type (member :changed :all :recoverable))
  (verbose-p nil :type boolean)
  (recoverable-p nil :type boolean)
  (noargs-p t :type boolean)
  (file-name nil)
  (dev-debug-p nil :type boolean)
  (settings (vector) :type vector))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("all" nil :all)
    ("save" nil :save)
    ("file" t :file)
    ("-debug" nil :dev-debug)
    ("help" nil :help)
    ("version" nil :version)))

(defun %print-help-usage (stream)
  "Write the usage lines and the options to STREAM."
  (format stream "Usage: ~a [-F DEVICE | --file=DEVICE] [SETTING]...
  or:  ~a [-F DEVICE | --file=DEVICE] [-a|--all]
  or:  ~a [-F DEVICE | --file=DEVICE] [-g|--save]
Print or change terminal characteristics.

Mandatory arguments to long options are mandatory for short options too.
  -a, --all          print all current settings in human-readable form
  -g, --save         print all current settings in a stty-readable form
  -F, --file=DEVICE  open and use DEVICE instead of standard input
      --help
         display this help and exit
      --version
         output version information and exit

Optional - before SETTING indicates negation.  An * marks non-POSIX
settings.  The underlying system defines which settings are available.

" *invocation-name* *invocation-name* *invocation-name*))

(defun %print-help-specials (stream)
  "Write the list of special characters to STREAM."
  (write-string "Special characters:
 * discard CHAR  CHAR will toggle discarding of output
   eof CHAR      CHAR will send an end of file (terminate the input)
   eol CHAR      CHAR will end the line
 * eol2 CHAR     alternate CHAR for ending the line
   erase CHAR    CHAR will erase the last character typed
   intr CHAR     CHAR will send an interrupt signal
   kill CHAR     CHAR will erase the current line
 * lnext CHAR    CHAR will enter the next character quoted
   quit CHAR     CHAR will send a quit signal
 * rprnt CHAR    CHAR will redraw the current line
   start CHAR    CHAR will restart the output after stopping it
   stop CHAR     CHAR will stop the output
   susp CHAR     CHAR will send a terminal stop signal
 * swtch CHAR    CHAR will switch to a different shell layer
 * werase CHAR   CHAR will erase the last word typed

"
                stream))

(defun %print-help-settings (stream)
  "Write the special settings to STREAM."
  (write-string "Special settings:
   N             set the input and output speeds to N bauds
   cols N        tell the kernel that the terminal has N columns
 * columns N     same as cols N
 * [-]drain      wait for transmission before applying settings (on by default)
   ispeed N      set the input speed to N
 * line N        use line discipline N
   min N         with -icanon, set N characters minimum for a completed read
   ospeed N      set the output speed to N
   rows N        tell the kernel that the terminal has N rows
   size          print the number of rows and columns according to the kernel
   speed         print the terminal speed
   time N        with -icanon, set read timeout of N tenths of a second

"
                stream))

(defun %print-help-control (stream)
  "Write the control settings to STREAM."
  (write-string "Control settings:
   [-]clocal     disable modem control signals
   [-]cread      allow input to be received
 * [-]crtscts    enable RTS/CTS handshaking
   csN           set character size to N bits, N in [5..8]
   [-]cstopb     use two stop bits per character (one with '-')
   [-]hup        send a hangup signal when the last process closes the tty
   [-]hupcl      same as [-]hup
   [-]parenb     generate parity bit in output and expect parity bit in input
   [-]parodd     set odd parity (or even parity with '-')
 * [-]cmspar     use \"stick\" (mark/space) parity

"
                stream))

(defun %print-help-input (stream)
  "Write the input settings to STREAM."
  (write-string "Input settings:
   [-]brkint     breaks cause an interrupt signal
   [-]icrnl      translate carriage return to newline
   [-]ignbrk     ignore break characters
   [-]igncr      ignore carriage return
   [-]ignpar     ignore characters with parity errors
 * [-]imaxbel    beep and do not flush a full input buffer on a character
   [-]inlcr      translate newline to carriage return
   [-]inpck      enable input parity checking
   [-]istrip     clear high (8th) bit of input characters
 * [-]iutf8      assume input characters are UTF-8 encoded
 * [-]iuclc      translate uppercase characters to lowercase
 * [-]ixany      let any character restart output, not only start character
   [-]ixoff      enable sending of start/stop characters
   [-]ixon       enable XON/XOFF flow control
   [-]parmrk     mark parity errors (with a 255-0-character sequence)
   [-]tandem     same as [-]ixoff

"
                stream))

(defun %print-help-output (stream)
  "Write the output settings to STREAM."
  (write-string "Output settings:
 * bsN           backspace delay style, N in [0..1]
 * crN           carriage return delay style, N in [0..3]
 * ffN           form feed delay style, N in [0..1]
 * nlN           newline delay style, N in [0..1]
 * [-]ocrnl      translate carriage return to newline
 * [-]ofdel      use delete characters for fill instead of NUL characters
 * [-]ofill      use fill (padding) characters instead of timing for delays
 * [-]olcuc      translate lowercase characters to uppercase
 * [-]onlcr      translate newline to carriage return-newline
 * [-]onlret     newline performs a carriage return
 * [-]onocr      do not print carriage returns in the first column
   [-]opost      postprocess output
 * tabN          horizontal tab delay style, N in [0..3]
 * tabs          same as tab0
 * -tabs         same as tab3
 * vtN           vertical tab delay style, N in [0..1]

"
                stream))

(defun %print-help-local (stream)
  "Write the local settings to STREAM."
  (write-string "Local settings:
   [-]crterase   echo erase characters as backspace-space-backspace
 * crtkill       kill all line by obeying the echoprt and echoe settings
 * -crtkill      kill all line by obeying the echoctl and echok settings
 * [-]ctlecho    echo control characters in hat notation ('^c')
   [-]echo       echo input characters
 * [-]echoctl    same as [-]ctlecho
   [-]echoe      same as [-]crterase
   [-]echok      echo a newline after a kill character
 * [-]echoke     same as [-]crtkill
   [-]echonl     echo newline even if not echoing other characters
 * [-]echoprt    echo erased characters backward, between '\\' and '/'
 * [-]extproc    enable \"LINEMODE\"; useful with high latency links
 * [-]flusho     discard output
   [-]icanon     enable special characters: erase, kill, werase, rprnt
   [-]iexten     enable non-POSIX special characters
   [-]isig       enable interrupt, quit, and suspend special characters
   [-]noflsh     disable flushing after interrupt and quit special characters
 * [-]prterase   same as [-]echoprt
 * [-]tostop     stop background jobs that try to write to the terminal
 * [-]xcase      with icanon, escape with '\\' for uppercase characters

"
                stream))

(defun %print-help-combinations (stream)
  "Write the first combination settings to STREAM."
  (write-string "Combination settings:
 * [-]LCASE      same as [-]lcase
   cbreak        same as -icanon
   -cbreak       same as icanon
   cooked        same as brkint ignpar istrip icrnl ixon opost isig
                 icanon, eof and eol characters to their default values
   -cooked       same as raw
   crt           same as echoe echoctl echoke
   dec           same as echoe echoctl echoke -ixany intr ^c erase 0177
                 kill ^u
 * [-]decctlq    same as [-]ixany
   ek            erase and kill characters to their default values
   evenp         same as parenb -parodd cs7
   -evenp        same as -parenb cs8
 * [-]lcase      same as xcase iuclc olcuc
   litout        same as -parenb -istrip -opost cs8
   -litout       same as parenb istrip opost cs7
 "
                stream))

(defun %print-help-more-combinations (stream)
  "Write the other combination settings to STREAM."
  (format stream "  nl            same as -icrnl -onlcr
   -nl           same as icrnl -inlcr -igncr onlcr -ocrnl -onlret
   oddp          same as parenb parodd cs7
   -oddp         same as -parenb cs8
   [-]parity     same as [-]evenp
   pass8         same as -parenb -istrip cs8
   -pass8        same as parenb istrip cs7
   raw           same as -ignbrk -brkint -ignpar -parmrk -inpck -istrip
                 -inlcr -igncr -icrnl -ixon -ixoff -icanon -opost
                 -isig -iuclc -ixany -imaxbel -xcase min 1 time 0
   -raw          same as cooked
   sane          same as cread -ignbrk brkint -inlcr -igncr icrnl
                 icanon iexten echo echoe echok -echonl -noflsh
                 -ixoff -iutf8 -iuclc -ixany imaxbel -xcase -olcuc -ocrnl
                 opost -ofill onlcr -onocr -onlret nl0 cr0 tab0 bs0 vt0 ff0
                 isig -tostop -ofdel -echoprt echoctl echoke -extproc -flusho,
                 all special characters to their default values

Handle the tty line connected to standard input.  Without arguments,
prints baud rate, line discipline, and deviations from stty sane.  In
settings, CHAR is taken literally, or coded as in ^c, 0x37, 0177 or
127; special values ^- or undef used to disable special characters.
~%~?" *help-header* '("stty")))

(defun print-help (&optional (stream *standard-output*))
  "Write the help text to STREAM."
  (%print-help-usage stream)
  (%print-help-specials stream)
  (%print-help-settings stream)
  (%print-help-control stream)
  (%print-help-input stream)
  (%print-help-output stream)
  (%print-help-local stream)
  (%print-help-combinations stream)
  (%print-help-more-combinations stream))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "stty" "David MacKenzie" stream))

(defun %match-long-quiet (name)
  "Match --NAME[=VAL] against *LONG-OPTIONS*.
Returns (values kind inline-val) or NIL on invalid."
  (multiple-value-bind (entry val)
      (match-long-option-arg name *long-options*)
    (when entry
      (values (third entry) val))))

(defun %set-file-device (config dev)
  (when (stty-config-file-name config)
    (diag "only one device may be specified")
    (maybe-exit +exit-failure+))
  (setf (stty-config-file-name config) dev))

(deftype arg-index ()
  "An index into the argument vector, or just past it."
  '(integer 0 #.(floor array-dimension-limit 2)))

(declaim (inline %note-operand %select-all %select-save))

(defun %note-operand (config arg)
  "Record in CONFIG that ARG is left over for the settings pass."
  (declare (type cstring arg))
  (unless (or (string= arg "-drain") (string= arg "drain"))
    (setf (stty-config-noargs-p config) nil)))

(defun %select-all (config)
  "Ask CONFIG for the human-readable listing of all settings."
  (setf (stty-config-verbose-p config) t
        (stty-config-output-type config) :all))

(defun %select-save (config)
  "Ask CONFIG for the stty-readable listing of the settings."
  (setf (stty-config-recoverable-p config) t
        (stty-config-output-type config) :recoverable))

(defun %file-long-option (config vec i inline-val)
  "Handle --file at index I of VEC, with INLINE-VAL after = if given.
   Returns the index of the next argument."
  (declare (type simple-vector vec)
           (type arg-index i))
  (cond (inline-val
         (%set-file-device config inline-val)
         (setf (svref vec i) nil)
         (1+ i))
        ((< (1+ i) (length vec))
         (%set-file-device config (svref vec (1+ i)))
         (setf (svref vec i) nil
               (svref vec (1+ i)) nil)
         (+ i 2))
        (t
         ;; getopt returns '?' for the missing argument: kept for pass 2.
         (setf (stty-config-noargs-p config) nil)
         (1+ i))))

(defun %long-option (config vec i arg)
  "Handle the long option ARG at index I of VEC.  Returns the index of the
   next argument, or NIL if ARG ends parsing (--help, --version)."
  (declare (type simple-vector vec)
           (type arg-index i)
           (type cstring arg))
  (multiple-value-bind (kind inline-val) (%match-long-quiet (subseq arg 2))
    (case kind
      ((:help :version)
       (setf (stty-config-action config) kind)
       nil)
      (:file
       (%file-long-option config vec i inline-val))
      ((:all :save :dev-debug)
       (case kind
         (:all (%select-all config))
         (:save (%select-save config))
         (t (setf (stty-config-dev-debug-p config) t)))
       (setf (svref vec i) nil)
       (1+ i))
      (t
       (%note-operand config arg)
       (1+ i)))))

(defun %short-cluster (config vec i arg)
  "Handle the short option cluster ARG at index I of VEC.  Returns the index
   of the next argument."
  (declare (type simple-vector vec)
           (type arg-index i)
           (type cstring arg))
  (flet ((consume (count)
           (loop for k from i below (+ i count)
                 do (setf (svref vec k) nil))
           (return-from %short-cluster (+ i count)))
         (reject ()
           (%note-operand config arg)
           (return-from %short-cluster (1+ i))))
    (loop for pos from 1 below (length arg)
          do (case (char arg pos)
               (#\a (%select-all config))
               (#\g (%select-save config))
               (#\F
                ;; The device is the rest of ARG, else the next argument.
                (cond ((< (1+ pos) (length arg))
                       (%set-file-device config (subseq arg (1+ pos)))
                       (consume 1))
                      ((< (1+ i) (length vec))
                       (%set-file-device config (svref vec (1+ i)))
                       (consume 2))
                      (t (reject))))
               (t (reject))))
    (consume 1)))

(defun %parse-argument (config vec i)
  "Handle the argument at index I of VEC.  Returns the index of the next
   argument, or NIL if parsing is over."
  (declare (type simple-vector vec)
           (type arg-index i))
  (let ((arg (cstr (svref vec i))))
    (cond ((string= arg "--")
           (setf (svref vec i) nil)
           nil)
          ((and (> (length arg) 2) (string= "--" arg :end2 2))
           (%long-option config vec i arg))
          ((and (> (length arg) 1) (char= (char arg 0) #\-))
           (%short-cluster config vec i arg))
          (t
           ;; A setting: left in VEC for pass 2.
           (%note-operand config arg)
           (1+ i)))))

(defun %check-output-style (config)
  "Exit with a diagnostic if the options of CONFIG exclude each other."
  (flet ((fail (message)
           (diag message)
           (maybe-exit +exit-failure+)))
    (when (and (stty-config-verbose-p config)
               (stty-config-recoverable-p config))
      (fail "the options for verbose and stty-readable output styles are~%~
             mutually exclusive"))
    (when (and (not (stty-config-noargs-p config))
               (or (stty-config-verbose-p config)
                   (stty-config-recoverable-p config)))
      (fail "when specifying an output style, modes may not be set"))))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into an STTY-CONFIG, as the first option pass
   of stty.c does."
  (declare (type list args))
  (let* ((config (make-stty-config))
         (vec (coerce args 'simple-vector)))
    (loop with i of-type arg-index = 0
          while (< i (length vec))
          do (let ((next (%parse-argument config vec i)))
               (if next
                   (setf i next)
                   (return))))
    ;; --help and --version win over conflicting output styles.
    (when (eq (stty-config-action config) :run)
      (%check-output-style config)
      (setf (stty-config-settings config) vec))
    config))

;;; cli-options.cl ends here
