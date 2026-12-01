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

(defun format-entry (octets quote-style)
  "print_envvar: format OCTETS (NAME=value) with optional QUOTE-STYLE."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (if (null quote-style)
      (byte-string octets)
      (flet ((quoted (start end)
               (quote-string octets quote-style start end :escape-space nil)))
        (let ((eq (position 61 octets))
              (len (length octets)))
          (if eq
              (concatenate 'string
                           (quoted 0 eq) "="
                           (if (< (1+ eq) len) (quoted (1+ eq) len) ""))
              (quoted 0 len))))))


;;; -S / --split-string parser

(defun %scan-varname (str start)
  "If STR at START begins with ${VARNAME} (valid C identifier), return
END-BRACE index."
  (declare (type fixnum start))
  (with-cstrings (str)
    (let ((len (length str)))
      (when (and (< (+ start 3) len)
                 (char= (char str (1+ start)) #\{)
                 (let ((c2 (char str (+ start 2))))
                   (or (alpha-char-p c2) (char= c2 #\_))))
        (let ((p (+ start 3)))
          (loop while (and (< p len)
                           (let ((c (char str p)))
                             (or (alphanumericp c) (char= c #\_))))
                do (incf p))
          (when (and (< p len) (char= (char str p) #\}))
            p))))))

(defstruct (env-split (:copier nil))
  (quote nil :type (member nil :single :double))
  (sep t :type boolean)
  (args nil :type list)
  (cur nil :type (or null string-stream)))

(declaim (inline %env-ensure-arg %env-emit-char %env-step-quote))
(defun %env-ensure-arg (st)
  "Flush any completed argument in ST and start a new buffer if at a separator."
  (declare (type env-split st))
  (when (env-split-sep st)
    (when (env-split-cur st)
      (push (get-output-stream-string (env-split-cur st)) (env-split-args st)))
    (setf (env-split-cur st) (make-string-output-stream)
          (env-split-sep st) nil)))

(defun %env-emit-char (st ch)
  "Append CH to ST's current argument, starting a new argument if needed."
  (declare (type env-split st)
           (type character ch))
  (%env-ensure-arg st)
  (write-char ch (the string-stream (env-split-cur st))))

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
            (write-string val (the string-stream (env-split-cur st))))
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
      ((c-isspace-p c)
       (if (env-split-quote st)
           (progn (%env-emit-char st c) (values (1+ i) nil))
           (progn (setf (env-split-sep st) t)
                  (values (or (position-if-not #'c-isspace-p str :start i) len)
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
      (when (env-split-cur st)
        (push (get-output-stream-string (env-split-cur st))
              (env-split-args st)))
      (nreverse (env-split-args st)))))


;;; Signal name / number resolution & manipulation

(defparameter *signal-table*
  '(("HUP" . 1) ("INT" . 2) ("QUIT" . 3) ("ILL" . 4) ("TRAP" . 5)
    ("ABRT" . 6) ("IOT" . 6) ("BUS" . 7) ("FPE" . 8) ("KILL" . 9)
    ("USR1" . 10) ("SEGV" . 11) ("USR2" . 12) ("PIPE" . 13) ("ALRM" . 14)
    ("TERM" . 15) ("STKFLT" . 16) ("CHLD" . 17) ("CLD" . 17) ("CONT" . 18)
    ("STOP" . 19) ("TSTP" . 20) ("TTIN" . 21) ("TTOU" . 22) ("URG" . 23)
    ("XCPU" . 24) ("XFSZ" . 25) ("VTALRM" . 26) ("PROF" . 27) ("WINCH" . 28)
    ("POLL" . 29) ("IO" . 29) ("PWR" . 30) ("SYS" . 31)))

(defconstant +rtmin+ 34)
(defconstant +rtmax+ 64)

(defun signal-number->name (sig)
  "Convert Linux signal number SIG to its canonical name (e.g., HUP, RTMIN+1)."
  (declare (type fixnum sig))
  (cond
    ((<= 1 sig 31)
     (car (find-if (lambda (e) (= sig (the fixnum (cdr e))))
                   (the list *signal-table*))))
    ((= sig +rtmin+) "RTMIN")
    ((= sig +rtmax+) "RTMAX")
    ((and (< +rtmin+ sig +rtmax+) (<= (- sig +rtmin+) (- +rtmax+ sig)))
     (format nil "RTMIN+~d" (- sig +rtmin+)))
    ((< +rtmin+ sig +rtmax+)
     (format nil "RTMAX-~d" (- +rtmax+ sig)))
    (t (format nil "SIG~d" sig))))

(declaim (ftype (function (cstring fixnum fixnum (integer 0 1000) &optional
                                   (integer 0 1000))
                          (values (or null (integer 0 1000)) &optional))
                %parse-bounded-uint))
(defun %parse-bounded-uint (str start end limit &optional (min-val 0))
  "Parse ASCII digits in STR[START..END) within [MIN-VAL..LIMIT], or NIL."
  (declare (type cstring str)
           (type fixnum start end)
           (type (integer 0 1000) limit min-val))
  (when (< start end)
    (loop with acc of-type (integer 0 1000) = 0
          for i of-type fixnum from start below end
          for d = (digit-char-p (char str i))
          unless d return nil
          do (let ((next (+ (* acc 10) d)))
               (declare (type (integer 0 10009) next))
               (when (> next limit)
                 (return nil))
               (setf acc next))
          finally (return (when (>= acc min-val) acc)))))

(defun %parse-rt-signal (spec start len)
  "Parse RTMIN[+k] or RTMAX[-k] in SPEC[START..LEN), returning 34..64 or NIL."
  (declare (type cstring spec)
           (type fixnum start len))
  (when (< (- len start) 5)
    (return-from %parse-rt-signal nil))
  (let* ((off (+ start 5))
         (min-p (string-equal spec "RTMIN" :start1 start :end1 off))
         (max-p (and (not min-p)
                     (string-equal spec "RTMAX" :start1 start :end1 off))))
    (unless (or min-p max-p)
      (return-from %parse-rt-signal nil))
    (let ((base (if min-p +rtmin+ +rtmax+))
          (op (if min-p #\+ #\-))
          (dir (if min-p 1 -1)))
      (declare (type (integer 34 64) base)
               (type (member -1 1) dir))
      (when (= off len)
        (return-from %parse-rt-signal base))
      (when (char= (char spec off) op)
        (let ((k (%parse-bounded-uint spec (1+ off) len (- +rtmax+ +rtmin+))))
          (when k
            (the (integer 34 64) (+ base (* dir k)))))))))

(defun parse-signal-spec (spec)
  "Parse signal name (with optional SIG prefix) or number (1..+SIGNUM-BOUND+).
   Returns signal number or NIL if invalid (including 0/EXIT)."
  (with-cstrings (spec)
    (let ((len (length spec)))
      (or (%parse-bounded-uint spec 0 len +signum-bound+ 1)
          (let ((start
                 (if (and (>= len 3) (string-equal spec "SIG" :end1 3)) 3 0)))
            (or (loop for (name . sig) in (the list *signal-table*)
                      when (string-equal spec (the cstring name) :start1 start)
                        return sig)
                (%parse-rt-signal spec start len)))))))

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
  "Bind SVAR to a pinned sigset populated with the current process signal mask."
  (let ((buf (gensym "SBUF-")))
    `(let ((,buf (make-array +sizeof-sigset+ :element-type '(unsigned-byte 8))))
       (sb-sys:with-pinned-objects (,buf)
         (let ((,svar (sb-sys:vector-sap ,buf)))
           (%sigemptyset ,svar)
           (unless (zerop (%sigprocmask 0 (sb-sys:int-sap 0) ,svar))
             (diag-errno (errno) "failed to get signal process mask")
             (maybe-exit +exit-canceled+))
           ,@body)))))

(defun apply-signal-mask (block-set unblock-set)
  "Update process signal mask for signals in BLOCK-SET / UNBLOCK-SET."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%with-sigmask (s)
    (loop for i from 1 to +signum-bound+
          for label = (cond ((aref block-set i)
                             (%sigaddset s i) "BLOCK")
                            ((aref unblock-set i)
                             (%sigdelset s i) "UNBLOCK"))
          when (and label *dev-debug*)
            do (vmsg "signal ~a (~d) mask set to ~a~%" (signal-number->name i) i
                     label))
    (unless (zerop (%sigprocmask +sig-setmask+ s (sb-sys:int-sap 0)))
      (diag-errno (errno) "failed to set signal process mask")
      (maybe-exit +exit-canceled+))))

(defun list-signal-handling ()
  "Print non-default (blocked/ignored) signal handling to standard error."
  (let ((sbuf (make-array +sizeof-sigaction+ :element-type '(unsigned-byte 8)))
        (err *error-output*))
    (%with-sigmask (s)
      (sb-sys:with-pinned-objects (sbuf)
        (let ((sv (sb-sys:vector-sap sbuf)))
          (loop for i from 1 to +signum-bound+
                when (zerop (%sigaction i (sb-sys:int-sap 0) sv))
                  do (let ((ignored
                            (= (sb-sys:signed-sap-ref-64 sv 0) +sig-ign+))
                           (blocked (= (%sigismember s i) 1)))
                       (when (or blocked ignored)
                         (format
                          err "~10a (~2d): ~:[~;BLOCK~]~:[~;,~]~:[~;IGNORE~]~%"
                          (signal-number->name i) i
                          blocked (and blocked ignored) ignored)))))))
    (finish-output err)))


;;; Environment vector helpers & execution

(declaim (inline %read-env0-octets))
(defun %read-env0-octets (file)
  "Read all raw bytes from FILE, or from standard input when FILE is \"-\"."
  (declare (type cstring file))
  (if (string= file "-")
      (let ((stream (sb-sys:make-fd-stream 0 :input t
                                           :element-type '(unsigned-byte 8)))
            (buf (make-array 256 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)))
        (loop for b = (read-byte stream nil nil)
              while b
              do (vector-push-extend b buf))
        (coerce buf '(simple-array (unsigned-byte 8) (*))))
      (handler-case
          (with-open-file
              (in file :direction :input :element-type '(unsigned-byte 8))
            (let ((arr (make-array (the fixnum (file-length in))
                                   :element-type '(unsigned-byte 8))))
              (read-sequence arr in)
              arr))
        (error ()
          (diag-errno sb-posix:enoent "cannot read ~a" (quoteaf-arg file))
          (maybe-exit +exit-canceled+)))))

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
  (let* ((assignment (cstr assignment))
         (eq (position #\= assignment))
         (name (subseq assignment 0 eq))
         (replaced nil)
         (out (loop for e in vec
                    collect (if (and (not replaced) (%entry-has-name-p e name))
                                (progn (setf replaced t) assignment)
                                e))))
    (if replaced out (append out (list assignment)))))

(defun exec-with-env (program argv-list env-list deferred-signals)
  "Replace environ with ENV-LIST, apply DEFERRED-SIGNALS, and execvp PROGRAM
   with ARGV-LIST. Only returns on failure (returning ERRNO)."
  (with-c-argv (eptrs env-list)
    (with-c-argv (aptrs argv-list)
      (let ((saved %environ))
        (setf %environ eptrs)
        ;; The array is freed below, so the environment must not be left
        ;; pointing at it.
        (unwind-protect
             (progn
               (apply-deferred-signals deferred-signals)
               (%execvp program aptrs)
               (errno))
          (setf %environ saved))))))

;;; api.cl ends here
