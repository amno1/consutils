;;; api.cl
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

;;; Core env helpers: gnulib quotearg styles, -S/--split-string parser,
;;; signal name/number resolution and signal manipulation, env0-from reader,
;;; environment vector manipulation, and execvp execution.

;;; Code:

(in-package :env.api)

(declaim (optimize (speed 3) (safety 1)))

;;; -S / --split-string parser

(declaim (inline %name-start-p))
(defun %name-start-p (c)
  "Return true if C can begin a C identifier."
  (declare (type character c))
  (or (alphabetic-char-p c :ascii) (char= c #\_)))

(defun %scan-varname (str start)
  "If STR has ${VARNAME} at START, where VARNAME is a valid C identifier,
return the index of the closing brace."
  (declare (type fixnum start))
  (with-cstrings (str)
    (let ((len (length str)))
      (when (and (< (+ start 3) len)
                 (char= (char str (1+ start)) #\{)
                 (%name-start-p (char str (+ start 2))))
        (let ((p (+ start 3)))
          (loop while (and (< p len)
                           (word-char-p (char str p) :ascii))
                do (incf p))
          (when (and (< p len) (char= (char str p) #\}))
            p))))))

(defstruct (env-split (:copier nil))
  (quote nil :type (member nil :single :double))
  (sep t :type boolean)
  (args nil :type list)
  (started-p nil :type boolean)         ; whether an argument is being made
  ;; One stream for all the arguments in turn.
  (cur (make-string-output-stream) :type string-stream))

(declaim (inline %env-ensure-arg %env-emit-char %env-step-quote))
(defun %env-ensure-arg (st)
  "Finish any completed argument in ST, and start a new buffer if ST is at a
separator."
  (declare (type env-split st))
  (when (env-split-sep st)
    (when (env-split-started-p st)
      (push (get-output-stream-string (env-split-cur st)) (env-split-args st)))
    (setf (env-split-started-p st) t
          (env-split-sep st) nil)))

(defun %env-emit-char (st ch)
  "Append CH to ST's current argument, starting a new argument if needed."
  (declare (type env-split st)
           (type character ch))
  (%env-ensure-arg st)
  (write-char ch (env-split-cur st)))

(defun %env-step-quote (st ch target-q)
  "Handle single or double quote CH for TARGET-Q (:SINGLE or :DOUBLE)."
  (declare (type env-split st) (type character ch))
  (let ((cur-q (env-split-quote st)))
    (if (or (null cur-q) (eq cur-q target-q))
        (progn
          (setf (env-split-quote st) (if cur-q nil target-q))
          (%env-ensure-arg st))
        (%env-emit-char st ch))))

(defun %env-step-backslash (st str i len)
  "Handle backslash escape at STR[I..LEN). Returns (VALUES NEXT-I STOP-P)."
  (declare (type env-split st) (type cstring str) (type fixnum i len))
  (let ((dq (eq (env-split-quote st) :double))
        (sq (eq (env-split-quote st) :single))
        (next (1+ i)))
    (declare (type fixnum next))
    (when (and sq (< next len) (case (char str next) ((#\\ #\') nil) (t t)))
      (%env-emit-char st #\\)
      (return-from %env-step-backslash (values next nil)))
    (when (>= next len)
      (diag "invalid backslash at end of string in -S")
      (maybe-exit +exit-canceled+))
    (let ((nc (char str next)))
      (case nc
        (#\c
         (when dq
           (diag "'\\c' must not appear in double-quoted -S string")
           (maybe-exit +exit-canceled+))
         (return-from %env-step-backslash (values (1+ next) t)))
        (#\_
         (if dq
             (%env-emit-char st #\Space)
             (setf (env-split-sep st) t)))
        (t
         (let ((ch (case nc
                     ((#\# #\$ #\') nc)
                     ((#\a #\b #\e) nil)
                     (t (let ((b (c-escape-byte nc)))
                          (and b (code-char b)))))))
           (unless ch
             (diag "invalid sequence '\\~c' in -S" nc)
             (maybe-exit +exit-canceled+))
           (%env-emit-char st ch))))
      (values (1+ next) nil))))

(defun %env-step-dollar (st str i)
  "Handle '$' or '${VAR}' at STR[I..). Returns NEXT-I."
  (declare (type env-split st) (type cstring str) (type fixnum i))
  (when (eq (env-split-quote st) :single)
    (%env-emit-char st #\$)
    (return-from %env-step-dollar (1+ i)))
  (let ((end (%scan-varname str i)))
    (unless end
      (diag "only ${VARNAME} expansion is supported, error at: ~a"
            (subseq str i))
      (maybe-exit +exit-canceled+))
    (let* ((name (subseq str (+ i 2) end))
           (val (sb-ext:posix-getenv name)))
      (if val
          (progn
            (%env-ensure-arg st)
            (vmsg "expanding ${~a} into ~a~%" name (quote-arg val))
            (write-string val (env-split-cur st)))
          (vmsg "replacing ${~a} with empty string~%" name)))
    (1+ end)))

(declaim (inline %env-step))
(defun %env-step (st str i len)
  "Advance one character or token at STR[I..LEN). Returns (VALUES NEXT-I
STOP-P)."
  (declare (type env-split st) (type cstring str) (type fixnum i len))
  (let ((c (char str i)))
    (cond
      ((case c ((#\' #\") t))
       (%env-step-quote st c (if (char= c #\') :single :double))
       (values (1+ i) nil))
      ((whitespace-char-p c :ascii)
       (if (env-split-quote st)
           (progn (%env-emit-char st c) (values (1+ i) nil))
           (progn (setf (env-split-sep st) t)
                  (values (or (position-if-not
                               (lambda (ch) (whitespace-char-p ch :ascii))
                               str :start i)
                              len)
                          nil))))
      ((and (char= c #\#) (env-split-sep st))
       (values i t))
      ((char= c #\\)
       (%env-step-backslash st str i len))
      ((char= c #\$)
       (values (%env-step-dollar st str i) nil))
      (t
       (%env-emit-char st c)
       (values (1+ i) nil)))))

(defun split-env-string (str)
  "Split STR according to GNU env -S rules. Exits 125 on syntax errors."
  (with-cstrings (str)
    (let ((len (length str))
          (st (make-env-split))
          (i 0))
      (declare (type fixnum len i))
      (loop while (< i len)
            do (multiple-value-bind (next stop-p) (%env-step st str i len)
                 (setf i next)
                 (when stop-p (return))))
      (when (env-split-quote st)
        (diag "no terminating quote in -S string")
        (maybe-exit +exit-canceled+))
      (when (env-split-started-p st)
        (push (get-output-stream-string (env-split-cur st))
              (env-split-args st)))
      (nreverse (env-split-args st)))))


;;; Signal name / number resolution & manipulation

(defun signal-number->name (sig)
  "Return the name of the signal SIG.  If it has no name, return SIGn."
  (declare (type fixnum sig))
  ;; The name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (sig-to-str sig)))
    (if (decimal-digit-char-p (char name 0) :ascii)
        (format nil "SIG~d" sig)
        name)))

(defun parse-signal-spec (spec)
  "Return the number of the signal that SPEC names.  SPEC is a name or a
number.  Return NIL if there is no such signal.  Signal 0, EXIT, does not
count."
  (declare (type string spec))
  ;; The signal number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sig (signal-number spec)))
    (and sig (plusp sig) sig)))

(defun %set-signal-handler (sig mode ignore-errors)
  (let ((sa-buf (make-array +sizeof-sigaction+ :element-type '(unsigned-byte 8)
                                               :initial-element 0)))
    (sb-sys:with-pinned-objects (sa-buf)
      (let* ((sa (sb-sys:vector-sap sa-buf))
             (rc (%sigaction sig (sb-sys:int-sap 0) sa)))
        (cond
          ((not (zerop rc))
           (unless ignore-errors
             (diag-errno (errno) "failed to get signal action for signal ~d"
                         sig)
             (maybe-exit +exit-canceled+))
           rc)
          (t
           (setf (sb-sys:signed-sap-ref-64 sa 0)
                 (if (eq mode :default) +sig-dfl+ +sig-ign+))
           (let ((rc2 (%sigaction sig sa (sb-sys:int-sap 0))))
             (when (and (not (zerop rc2))
                        (not ignore-errors))
               (diag-errno (errno) "failed to set signal action for signal ~d"
                           sig)
               (maybe-exit +exit-canceled+))
             rc2)))))))

(defun %apply-signal-mode (sig mode)
  "Apply or defer signal reset for SIG under MODE. Return T if deferred."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (act-mode ignore-err)
      (ecase mode
        (:default (values :default nil))
        (:default-noerr (values :default t))
        (:ignore (values :ignore nil))
        (:ignore-noerr (values :ignore t)))
    (let* ((defer-p (and (case sig ((7 11) t)) (eq act-mode :default)))
           (rc (if defer-p 0 (%set-signal-handler sig act-mode ignore-err))))
      (when *dev-debug*
        (vmsg "Reset signal ~a (~d) to ~a~:[ (failure ignored)~;~]~%"
              (signal-number->name sig) sig
              (if (eq act-mode :default) "DEFAULT" "IGNORE")
              (zerop rc)))
      defer-p)))

(defun reset-signal-handlers (signal-modes)
  "Apply DEFAULT/IGNORE handlers from SIGNAL-MODES array (1..64).
Returns list of deferred (SIG . :DEFAULT) entries for SIGBUS/SIGSEGV."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for i from 1 to +signum-bound+
        for mode = (aref signal-modes i)
        when (and mode (%apply-signal-mode i mode))
          collect (cons i :default)))

(defun apply-deferred-signals (deferred)
  "Apply deferred SIGBUS/SIGSEGV defaults immediately prior to execvp."
  (dolist (entry deferred)
    (%set-signal-handler (car entry) (cdr entry) t)))

(defmacro %with-sigmask ((svar) &body body)
  "Bind SVAR to a pinned sigset that holds the current signal mask of the
process."
  (let ((buf (gensym "SBUF-")))
    `(let ((,buf (make-array +sizeof-sigset+
                             :element-type '(unsigned-byte 8))))
       (sb-sys:with-pinned-objects (,buf)
         (let ((,svar (sb-sys:vector-sap ,buf)))
           (%sigemptyset ,svar)
           (unless (zerop (%sigprocmask 0 (sb-sys:int-sap 0) ,svar))
             (diag-errno (errno) "failed to get signal process mask")
             (maybe-exit +exit-canceled+))
           ,@body)))))

(defun apply-signal-mask (block-set &optional unblock-set)
  "Update process signal mask for signals in BLOCK-SET / UNBLOCK-SET."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%with-sigmask (s)
    (loop for i from 1 to +signum-bound+
          for label = (cond ((aref block-set i)
                             (%sigaddset s i) "BLOCK")
                            ((and unblock-set (aref unblock-set i))
                             (%sigdelset s i) "UNBLOCK"))
          when (and label *dev-debug*)
            do (vmsg "signal ~a (~d) mask set to ~a~%"
                     (signal-number->name i) i label))
    (unless (zerop (%sigprocmask +sig-setmask+ s (sb-sys:int-sap 0)))
      (diag-errno (errno) "failed to set signal process mask")
      (maybe-exit +exit-canceled+))))

(defun %print-signal-handling-line (err i blocked ignored)
  (when (or blocked ignored)
    (format err "~10a (~2d): ~:[~;BLOCK~]~:[~;,~]~:[~;IGNORE~]~%"
            (signal-number->name i) i
            blocked (and blocked ignored) ignored)))

(defun list-signal-handling ()
  "Print non-default (blocked/ignored) signal handling to standard error."
  (let ((sbuf (make-array +sizeof-sigaction+ :element-type '(unsigned-byte 8)))
        (err *error-output*))
    (%with-sigmask (s)
      (sb-sys:with-pinned-objects (sbuf)
        (loop with sv = (sb-sys:vector-sap sbuf)
              for i from 1 to +signum-bound+
              when (zerop (%sigaction i (sb-sys:int-sap 0) sv))
                do (%print-signal-handling-line
                    err i
                    (= (%sigismember s i) 1)
                    (= (sb-sys:signed-sap-ref-64 sv 0) +sig-ign+)))))
    (finish-output err)))


;;; Environment vector helpers & execution

(defun %read-env0-octets (file)
  "Read all raw bytes from FILE, or from standard input when FILE is \"-\"."
  (declare (type cstring file))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (octets errno)
      (handler-case
          (if (string= file "-")
              (read-all-fd 0)
              (let ((fd (sb-posix:open file sb-posix:o-rdonly)))
                (unwind-protect (read-all-fd fd)
                  (sb-posix:close fd))))
        (sb-posix:syscall-error (e)
          (values nil (sb-posix:syscall-errno e))))
    (unless octets
      (diag-errno errno "cannot read ~a" (quoteaf-arg file))
      (maybe-exit +exit-canceled+))
    octets))

(defun read-env0-file (file)
  "Read NUL-delimited environment entries from FILE (or stdin if \"-\")."
  (with-cstrings (file)
    (let* ((octets (%read-env0-octets file))
           (len (length octets)))
      (declare (type (simple-array (unsigned-byte 8) (*)) octets)
               (type fixnum len))
      (when (and (plusp len) (/= (aref octets (1- len)) 0))
        (diag "~a: file must end with a NUL byte" (quotef-arg file))
        (maybe-exit +exit-canceled+))
      (loop with start of-type fixnum = 0
            while (< start len)
            for nul of-type fixnum = (position 0 octets :start start)
            collect (byte-string octets start nul)
            do (setf start (1+ nul))))))

(defun %entry-name-end (entry)
  (with-cstrings (entry)
    (position #\= entry)))

(defun %entry-has-name-p (entry name)
  (with-cstrings (name entry)
    (let ((eq (%entry-name-end entry)))
      (and eq (= eq (length name)) (string= entry name :end1 eq)))))

(defun env-vector-unset (vec name)
  "Remove all entries with NAME from VEC."
  (with-cstrings (name)
    (when (or (zerop (length name)) (find #\= name))
      (diag-errno sb-posix:einval "cannot unset ~a" (quoteaf-arg name))
      (maybe-exit +exit-canceled+))
    (remove-if (lambda (e) (%entry-has-name-p e name)) vec)))

(defun env-vector-set (vec assignment)
  "Replace first entry matching NAME= in VEC, or append ASSIGNMENT."
  ;; Entries may be strings or octet vectors; cstring specializes STRING=.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((assignment (cstr assignment))
         (eq (position #\= assignment))
         (nlen (or eq (length assignment)))
         (replaced nil)
         (rev nil))
    (dolist (e vec)
      (let ((s (cstr e)))
        (if (and (not replaced)
                 (eql (position #\= s) nlen)
                 (string= s assignment :end1 nlen :end2 nlen))
            (progn
              (setf replaced t)
              (push assignment rev))
            (push e rev))))
    (unless replaced
      (push assignment rev))
    (nreverse rev)))

(defun exec-with-env (program argv-list env-list deferred-signals)
  "Replace environ with ENV-LIST, apply DEFERRED-SIGNALS, and execvp PROGRAM
   with ARGV-LIST. Only returns on failure (returning ERRNO)."
  (let ((fmt (name-external-format)))
    (with-c-argv (eptrs env-list fmt)
      (with-c-argv (aptrs argv-list fmt)
        (let ((saved %c-environ))
          (setf %c-environ eptrs)
          ;; The array is freed below, so the environment must not be left
          ;; pointing at it.
          (unwind-protect
               (progn
                 (apply-deferred-signals deferred-signals)
                 (%execvp program aptrs)
                 (errno))
            (setf %c-environ saved)))))))


;;; Host-safe execution via spawn-process

(defconstant +unignorable-sigmask+
  (logior (ash 1 (1- 9)) (ash 1 (1- 19)))
  "The mask bits of SIGKILL (9) and SIGSTOP (19), which cannot be ignored or
blocked.")

(defun %coerce-signal-number (s)
  "Return the number, from 1 to +SIGNUM-BOUND+, of the signal that S stands
for.  S is an integer, a string or a symbol."
  ;; Mixed public input representation.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (and (integerp s) (<= 1 s +signum-bound+) s)
      (parse-signal-spec (princ-to-string s))
      (error "env: ~a: invalid signal" s)))

(defun %coerce-sigmask (spec)
  "Convert integer mask, 65-elt boolean vector, or signal list/spec to uint64."
  ;; Mixed public input representation.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((null spec) 0)
        ((integerp spec) (logand spec #xffffffffffffffff))
        ((and (vectorp spec) (not (stringp spec)))
         (loop with mask = 0
               for i from 1 to (min +signum-bound+ (1- (length spec)))
               when (aref spec i)
                 do (setf mask (logior mask (ash 1 (1- i))))
               finally (return mask)))
        (t
         (let ((mask 0))
           (dolist (s (if (listp spec) spec (list spec)) mask)
             (setf mask (logior mask
                                (ash 1 (1- (%coerce-signal-number s))))))))))

(defun %mark-signal-modes (modes spec mode)
  "Set MODE in MODES for every signal specified by mask, vector, or list SPEC."
  ;; Mixed public input representation.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((or (null spec) (integerp spec)
             (and (vectorp spec) (not (stringp spec))))
         (loop with mask = (%coerce-sigmask spec)
               for i from 1 to +signum-bound+
               when (logbitp (1- i) mask)
                 do (setf (aref modes i) mode)))
        (t
         (dolist (s (if (listp spec) spec (list spec)))
           (setf (aref modes (%coerce-signal-number s)) mode)))))

(defun env-signals->masks (default ignore block)
  "Convert DEFAULT, IGNORE, and BLOCK signal specs into three disjoint 64 bit
masks:
\(VALUES DEFAULT-MASK IGNORE-MASK BLOCK-MASK). When a signal appears in both
DEFAULT and IGNORE, IGNORE wins (matching CLI order)."
  ;; Mixed public input representation.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((modes (make-array (1+ +signum-bound+) :initial-element nil))
        (blk-mask (%coerce-sigmask block))
        (dfl-mask 0)
        (ign-mask 0))
    (%mark-signal-modes modes default :default)
    (%mark-signal-modes modes ignore :ignore)
    (loop for i from 1 to +signum-bound+
          for m = (aref modes i)
          when (eq m :default)
            do (setf dfl-mask (logior dfl-mask (ash 1 (1- i))))
          when (eq m :ignore)
            do (setf ign-mask (logior ign-mask (ash 1 (1- i)))))
    (values dfl-mask ign-mask blk-mask)))

(defun %status-mask (line)
  "Return the hexadecimal mask that follows the name in LINE, or NIL."
  ;; The mask is 64 bits.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((start (position-if #'hex-digit-char-p line :start 7)))
    (when start
      (parse-integer line :start start :radix 16 :junk-allowed t))))

(defun %read-proc-sigmasks ()
  "Return (VALUES SIGIGN SIGBLK) bitmasks from /proc/self/status."
  ;; Parsed integers are 64-bit unsigned.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (with-open-file (s "/proc/self/status")
        (loop with ign = 0
              with blk = 0
              for line = (read-line s nil)
              while line
              when (eql 0 (search "SigIgn:" line))
                do (setf ign (or (%status-mask line) ign))
              when (eql 0 (search "SigBlk:" line))
                do (setf blk (or (%status-mask line) blk))
              finally (return (values ign blk))))
    (file-error ()
      (values 0 0))))

(defun %list-child-signal-handling (dfl-mask ign-mask blk-mask err)
  "Print the child process's effective blocked/ignored signals to ERR."
  ;; 64-bit bitmask arithmetic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (base-ign base-blk) (%read-proc-sigmasks)
    (loop with ign-eff = (logandc2 ign-mask +unignorable-sigmask+)
          with blk-eff = (logandc2 blk-mask +unignorable-sigmask+)
          with child-ign = (logior (logandc2 base-ign dfl-mask) ign-eff)
          with child-blk = (logior base-blk blk-eff)
          for i from 1 to +signum-bound+
          unless (or (= i 32) (= i 33))
            do (%print-signal-handling-line
                err i
                (logbitp (1- i) child-blk)
                (logbitp (1- i) child-ign)))
    (finish-output err)))

(defun %exec-failure-code (serr prog)
  "Report that PROG could not be executed, with errno SERR, and return the
exit status for that."
  (declare (type fixnum serr))
  (let ((status (if (= serr sb-posix:enoent)
                    +exit-enoent+
                    +exit-cannot-invoke+)))
    (diag-errno serr "~a" (quote-arg prog))
    (when (and (= status +exit-enoent+)
               (stringp prog)
               (some (lambda (c) (whitespace-char-p c :ascii)) prog))
      (diag "use -[v]S to pass options in shebang lines"))
    status))

(defun %spawn-failure-code (stage serr prog chdir)
  "Report why PROG did not run, and return the exit status for that.  STAGE
says where it failed, SERR is the errno, and CHDIR is the directory that was
asked for."
  (case stage
    (:execve
     (%exec-failure-code serr prog))
    (:chdir
     (diag-errno serr "cannot change directory to ~a" (quoteaf-arg chdir))
     +exit-canceled+)
    ((nil :already-reaped)
     (diag-errno serr "cannot wait for ~a" (quote-arg prog))
     +exit-canceled+)
    (t
     (diag-errno serr "cannot execute ~a" (quote-arg prog))
     +exit-canceled+)))

(defun spawn-env (command &key (environment nil env-supplied-p)
                               argv0 chdir
                               (default-signals 0)
                               (ignore-signals 0)
                               (block-signals 0)
                               list-signal-handling
                               (error-stream *error-output*)
                               (wait t))
  "Spawn COMMAND in a child process with optional ENVIRONMENT, CHDIR, ARGV0,
and signal masks without mutating host CWD, environ, or signal handlers.

When WAIT is T (default), returns (VALUES EXIT-STATUS NIL 0) on child exit or
\(VALUES NIL FAIL-CODE ERRNO) on launch/wait failure.
When WAIT is NIL, returns (VALUES PID NIL 0) or (VALUES NIL FAIL-CODE ERRNO)."
  ;; Public API accepting strings, octet vectors, signal specs/masks.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((cmd-list (if (listp command) command (list command)))
         (prog (first cmd-list))
         (dfl-mask (%coerce-sigmask default-signals))
         (ign-mask (%coerce-sigmask ignore-signals))
         (blk-mask (%coerce-sigmask block-signals)))
    (unless (and cmd-list prog)
      (diag "missing command")
      (return-from spawn-env (values nil +exit-canceled+ 0)))
    (unless (zerop (logand dfl-mask ign-mask))
      (error "env: signals cannot be set to both default and ignore"))
    (when list-signal-handling
      (%list-child-signal-handling dfl-mask ign-mask blk-mask error-stream))
    (multiple-value-bind (res stage-or-sig serr)
        (apply #'spawn-process cmd-list
               :flags +spawn-reset-signals+
               :argv0 argv0
               :chdir chdir
               :default-sigmask dfl-mask
               :ignore-sigmask ign-mask
               :block-sigmask blk-mask
               :wait wait
               (when env-supplied-p (list :environment environment)))
      (if res
          (values res nil 0)
          (values nil
                  (%spawn-failure-code stage-or-sig serr prog chdir)
                  serr)))))

;;; api.cl ends here
