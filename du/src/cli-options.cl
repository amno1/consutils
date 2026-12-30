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

;;; Command-line option parsing for du, matching GNU du.c's getopt_long,
;;; block-size/threshold/time-style validation, and error diagnostics.

;;; Code:

(in-package #:du.driver)

(declaim (optimize (speed 3) (safety 1)))

(defparameter *time-args*
  '(("atime" . :atime)
    ("access" . :atime)
    ("use" . :atime)
    ("ctime" . :ctime)
    ("status" . :ctime)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("all" nil #\a)
    ("apparent-size" nil #\A)
    ("block-size" :required #\B)
    ("bytes" nil #\b)
    ("count-links" nil #\l)
    ("dereference" nil #\L)
    ("dereference-args" nil #\D)
    ("exclude" :required :exclude)
    ("exclude-from" :required #\X)
    ("files0-from" :required :files0-from)
    ("human-readable" nil #\h)
    ("inodes" nil :inodes)
    ("si" nil :si)
    ("max-depth" :required #\d)
    ("null" nil #\0)
    ("no-dereference" nil #\P)
    ("one-file-system" nil #\x)
    ("separate-dirs" nil #\S)
    ("summarize" nil #\s)
    ("total" nil #\c)
    ("threshold" :required #\t)
    ("time" :optional :time)
    ("time-style" :required :time-style)
    ("help" nil :help)
    ("version" nil :version)))

(defparameter *help-before-h*
  "Usage: ~a [OPTION]... [FILE]...
  or:  ~a [OPTION]... --files0-from=F
Summarize device usage of the set of FILEs, recursively for directories.

Mandatory arguments to long options are mandatory for short options too.
  -0, --null            end each output line with NUL, not newline
  -a, --all             write counts for all files, not just directories
  -A, --apparent-size   print apparent sizes rather than device usage
  -B, --block-size=SIZE scale sizes by SIZE before printing them; e.g., '-BM'
                          prints sizes in units of 1,048,576 bytes
  -b, --bytes           equivalent to '--apparent-size --block-size=1'
  -c, --total           produce a grand total
  -D, --dereference-args  dereference only symlinks that are listed on the
                          command line
  -d, --max-depth=N     print the total for a directory (or file, with --all)
                          only if it is N or fewer levels below the command
                          line argument;  --max-depth=0 is the same as
                          --summarize
      --files0-from=F   summarize device usage of the NUL-terminated file names
                          specified in file F;  if F is -, read names from
                          standard input
"
  "du's help up to the options from -H on; takes the program name twice.")

(defparameter *help-from-h*
  "  -H                    equivalent to --dereference-args (-D)
  -h, --human-readable  print sizes in human readable format (e.g., 1K 234M 2G)
      --inodes          list inode usage information instead of block usage
  -k                    like --block-size=1K
  -L, --dereference     dereference all symbolic links
  -l, --count-links     count sizes many times if hard linked
  -m                    like --block-size=1M
  -P, --no-dereference  don't follow any symbolic links (this is the default)
  -S, --separate-dirs   for directories do not include size of subdirectories
      --si              like -h, but use powers of 1000 not 1024
  -s, --summarize       display only a total for each argument
  -t, --threshold=SIZE  exclude entries smaller than SIZE if positive,
                          or entries greater than SIZE if negative
      --time            show time of the last modification of any file in the
                          directory, or any of its subdirectories
      --time=WORD       show time as WORD instead of modification time:
                          atime, access, use, ctime or status
      --time-style=STYLE  time/date format with --time: full-iso, long-iso,
                          iso, or +FORMAT
  -X, --exclude-from=FILE  exclude files that match any pattern in FILE
      --exclude=PATTERN    exclude files that match PATTERN
  -x, --one-file-system    skip directories on different file systems
      --help     display this help and exit
      --version  output version information and exit
"
  "The rest of du's help.")

(defun print-help (&optional (stream *standard-output*))
  ;; The format control is kept in a variable.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (format stream *help-before-h* *invocation-name* *invocation-name*)
  (write-string *help-from-h* stream)
  (format stream "~%~?" *help-header* '("du")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "du"
                      "Torbjorn Granlund, David MacKenzie,
Paul Eggert, and Jim Meyering"
                      stream))

(defun %valid-names (specs)
  "Return the list of valid arguments of SPECS, synonyms on one line."
  (let ((groups nil))
    (loop for (name . value) in specs
          for group = (assoc value groups :test #'equal)
          do (if group
                 (push name (cdr group))
                 (push (list value name) groups)))
    (loop for group in (nreverse groups)
          collect (nreverse (cdr group)))))

(defun %argmatch-fail (problem value option specs usage-p)
  "Print that VALUE is not a valid argument for OPTION, list SPECS, and exit."
  (let ((message (argmatch-message problem value option (%valid-names specs))))
    (cond (usage-p (program-usage-failure "~a" message))
          (t (diag "~a" message)
             (sb-ext:exit :code 1 :abort t)))))

(defun %argmatch (value option specs &key (usage-p t))
  "Return what VALUE, which may be abbreviated, stands for in SPECS.

OPTION is what the diagnostic names, and USAGE-P adds the help hint to it."
  (multiple-value-bind (meaning problem) (argmatch value specs)
    (if problem
        (%argmatch-fail problem value option specs usage-p)
        meaning)))

(defun %exclude-lines (text config)
  "Add to CONFIG the patterns that the lines of TEXT hold."
  (declare (type string text))
  ;; The lines are of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with len = (length text)
        with start = 0
        while (< start len)
        for end = (or (position #\Newline text :start start) len)
        for last = (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                                    text :start start :end end :from-end t)
        do (when last
             (push (cstr (subseq text start (1+ last)))
                   (du-config-excludes config)))
           (setf start (1+ end))))

(defun %read-file (path)
  "Return the bytes of the file PATH, or of standard input if it is \"-\",
and NIL, or NIL and the errno."
  (declare (type string path))
  ;; The descriptor and the errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (string= path "-")
      (read-all-fd 0)
      (handler-case (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                      (unwind-protect (read-all-fd fd)
                        (sb-posix:close fd)))
        (sb-posix:syscall-error (e)
          (values nil (sb-posix:syscall-errno e))))))

(defun %read-exclude-file (path config)
  "Add to CONFIG the patterns in the file PATH; return false if it cannot be
read."
  (declare (type string path))
  ;; The bytes are of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (octets err) (%read-file path)
    (cond (err (diag-errno err "~a" (quotef-arg path))
               nil)
          (t (%exclude-lines (system-string octets (length octets)) config)
             t))))

(defun %die-bad-value (problem opt-name value)
  "Print what PROBLEM there is with VALUE of the option OPT-NAME, and exit."
  (diag (case problem
          (:suffix "invalid suffix in ~a argument ~a")
          (:overflow "~a argument ~a too large")
          (t "invalid ~a argument ~a"))
        opt-name (quote-arg value))
  (sb-ext:exit :code 1 :abort t))

(declaim (inline %set-units))
(defun %set-units (config block-size human-opts)
  "Make CONFIG print sizes in BLOCK-SIZE units, or as HUMAN-OPTS says."
  (setf (du-config-block-size config) block-size
        (du-config-human-opts config) human-opts))

(defun %set-block-size (config value opt-name)
  "Apply -B VALUE, given as OPT-NAME, to CONFIG."
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (block-size human-opts problem) (parse-block-size value)
    (unless block-size
      (%die-bad-value problem opt-name value))
    (%set-units config block-size human-opts)))

(defun %set-threshold (config value opt-name)
  "Apply --threshold VALUE, given as OPT-NAME, to CONFIG."
  ;; Thresholds are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (threshold problem) (parse-threshold value)
    (cond ((null threshold) (%die-bad-value problem opt-name value))
          ((eq threshold :neg-zero)
           (diag "invalid --threshold argument '-0'")
           (sb-ext:exit :code 1 :abort t))
          (t (setf (du-config-threshold config) threshold)))))

(defun %set-max-depth (config value)
  "Apply --max-depth VALUE to CONFIG; return false if it is no number."
  (declare (type string value))
  ;; Depths are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((depth (parse-depth value)))
    (if depth
        (setf (du-config-max-depth config) depth
              (du-config-max-depth-specified config) t)
        (diag "invalid maximum depth ~a" (quote-arg value)))
    (and depth t)))

(defun %apply-flag (config key)
  "Record in CONFIG the option KEY, which takes no argument."
  (case key
    (#\0 (setf (du-config-null-terminate config) t))
    (#\a (setf (du-config-all config) t))
    (#\A (setf (du-config-apparent-size config) t))
    (#\c (setf (du-config-total config) t))
    (#\l (setf (du-config-count-links config) t))
    (#\s (setf (du-config-summarize config) t))
    (#\x (setf (du-config-one-file-system config) t))
    ((#\H #\D) (setf (du-config-symlink-mode config) :comfollow))
    (#\L (setf (du-config-symlink-mode config) :logical))
    (#\P (setf (du-config-symlink-mode config) :physical))
    (#\S (setf (du-config-separate-dirs config) t))
    (:inodes (setf (du-config-inodes config) t))
    (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
    (:version (print-version) (finish-output)
              (sb-ext:exit :code 0 :abort t))))

(defun %apply-setting-option (config key value opt-name)
  "Record in CONFIG the option KEY with VALUE, given as OPT-NAME."
  (declare (type (or null string) value))
  (case key
    (#\b (setf (du-config-apparent-size config) t)
         (%set-units config 1 nil))
    (#\h (%set-units config 1 *human-options*))
    (:si (%set-units config 1 *si-options*))
    (#\k (%set-units config 1024 nil))
    (#\m (%set-units config (* 1024 1024) nil))
    (#\B (%set-block-size config value opt-name))
    (#\t (%set-threshold config value opt-name))
    (:exclude (push value (du-config-excludes config)))
    (:files0-from (setf (du-config-files0-from config) value))
    (:time-style (setf (du-config-time-style config) value))
    (:time (setf (du-config-show-time config) t
                 (du-config-time-type config)
                 (if value (%argmatch value "--time" *time-args*) :mtime)))
    (t (%apply-flag config key))))

(defun %apply-option (config key value opt-name)
  "Record in CONFIG the option KEY with VALUE, given as OPT-NAME.

Returns false if the value is bad but parsing should go on."
  (declare (type (or null string) value))
  (case key
    (#\d (%set-max-depth config value))
    (#\X (%read-exclude-file value config))
    (t (%apply-setting-option config key value opt-name)
       t)))

(defun %check-summarize (config)
  "Reject what --summarize cannot go with."
  (when (and (du-config-all config) (du-config-summarize config))
    (program-usage-failure "cannot both summarize and show all entries"))
  (when (and (du-config-summarize config)
             (du-config-max-depth-specified config))
    (if (zerop (du-config-max-depth config))
        (diag "warning: summarizing is the same as using --max-depth=0")
        ;; Matches GNU du's exact fatal wording despite the "warning:" prefix.
        (program-usage-failure
         "warning: summarizing conflicts with --max-depth=~d"
         (du-config-max-depth config)))))

(defun %check-inodes (config)
  "Warn about options in CONFIG that have no effect with --inodes."
  (when (and (du-config-inodes config) (du-config-apparent-size config))
    (diag "warning: options --apparent-size and -b are ineffective ~
           with --inodes")))

(defun %environment-time-style ()
  "Return the time style that TIME_STYLE asks for."
  (let ((env (let ((e (sb-ext:posix-getenv "TIME_STYLE")))
               (and e (cstr e)))))
    (declare (type (or null cstring) env))
    (cond ((or (null env) (string= env "locale")) "long-iso")
          ((and (plusp (length env)) (char= (char env 0) #\+))
           (subseq env 0 (position #\Newline env)))
          (t
           (loop while (and (>= (length env) 6)
                            (string= env "posix-" :end1 6))
                 do (setf env (subseq env 6)))
           env))))

(defun %bad-time-style (style problem)
  "Print that STYLE is not a valid time style, as PROBLEM says, and exit."
  (program-usage-failure
   "~a argument ~a for 'time style'~%~
    Valid arguments are:~%~
    ~{  - ~a~%~}  ~
    - +FORMAT (e.g., +%H:%M) for a 'date'-style format"
   (if (eq problem :ambiguous) "ambiguous" "invalid")
   (quote-arg style)
   (mapcar #'car *time-style-args*)))

(defun %set-time-format (config)
  "Work out the format of the times CONFIG asks to be shown."
  (when (du-config-show-time config)
    (let ((style (cstr (or (du-config-time-style config)
                           (%environment-time-style)))))
      (multiple-value-bind (format problem) (time-style-format style)
        (when problem
          (%bad-time-style style problem))
        (setf (du-config-time-format config) (cstr format))))))

(defun %reject-operands (operands)
  "Exit because OPERANDS were given along with --files0-from."
  (program-usage-failure "extra operand ~a~%~
                          file operands cannot be combined with --files0-from"
                         (quote-arg (first operands))))

(defun %scan-options (args config)
  "Apply the options in ARGS to CONFIG; return the operands and success."
  (let* ((ok t)
         (operands
           (with-cli-args (args :long *long-options*
                                :short "0aAB:bcDd:hHklLmPSst:X:x"
                                :fail #'usage-failure
                                :diag-long-arg-p t
                                :key key
                                :value value
                                :opt-name raw)
             ((#\0 #\a #\A #\b #\c #\D #\h #\H #\k #\l #\L #\m #\P #\S #\s #\x
               #\d #\t #\B #\X
               :exclude :files0-from :inodes :si :time :time-style
               :help :version)
              (unless (%apply-option config key value
                                     (if (stringp raw)
                                         (concatenate 'string "--" raw)
                                         (format nil "-~c" raw)))
                (setf ok nil))))))
    (values operands ok)))

(defun %default-block-size (config)
  "Give CONFIG the block size that the environment asks for."
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (block-size human-opts problem fallback)
      (parse-block-size nil)
    (declare (ignore problem))
    (%set-units config (or block-size fallback) human-opts)))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) for du. Exits 1 on usage errors."
  (let ((config (make-du-config)))
    (%default-block-size config)
    (multiple-value-bind (operands ok) (%scan-options args config)
      (unless ok
        (try-help-and-exit 1))
      (%check-summarize config)
      (%check-inodes config)
      (finish-du-config config)
      (%set-time-format config)
      (when (and (du-config-files0-from config) operands)
        (%reject-operands operands))
      (setf (du-config-excludes config) (nreverse (du-config-excludes config))
            (du-config-files config)
            (if (du-config-files0-from config) nil (or operands '(".")))))
    config))

;;; cli-options.cl ends here
