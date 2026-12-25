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

;;; Terminal mode/control tables, termios/winsize syscalls, speed/integer/char
;;; parsing, display formatting, and mode application/comparison for stty.
;;; Constants below are glibc x86_64 values (plus sb-posix where exported);
;;; see stty/src/platform.cl for other targets.

;;; Code:

(in-package :stty.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +sane-set+ 1)
(defconstant +sane-unset+ 2)
(defconstant +rev+ 4)
(defconstant +omit+ 8)

(deftype mode-type () '(member :control :input :output :local :combination))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct mode-entry
    (name "" :type cstring)
    (type :control :type mode-type)
    (flags 0 :type fixnum)
    (bits 0 :type (unsigned-byte 32))
    (mask 0 :type (unsigned-byte 32)))

  (defmethod make-load-form ((entry mode-entry) &optional environment)
    (make-load-form-saving-slots entry :environment environment))

  (defun %m (name type flags bits mask)
    (make-mode-entry :name name :type type :flags flags
                     :bits bits :mask mask)))

(defmacro compile-time-list (&rest forms)
  "A list of the values of FORMS, which are evaluated while compiling.  The
list is stored in the compiled file, so building it costs nothing at startup."
  `(quote ,(mapcar #'eval forms)))

(defparameter *mode-info*
  (compile-time-list
   (%m "parenb"   :control +rev+ +parenb+ 0)
   (%m "parodd"   :control +rev+ +parodd+ 0)
   (%m "cmspar"   :control +rev+ +cmspar+ 0)
   (%m "cs5"      :control 0 +cs5+ +csize+)
   (%m "cs6"      :control 0 +cs6+ +csize+)
   (%m "cs7"      :control 0 +cs7+ +csize+)
   (%m "cs8"      :control 0 +cs8+ +csize+)
   (%m "hupcl"    :control +rev+ +hupcl+ 0)
   (%m "hup"      :control (logior +rev+ +omit+) +hupcl+ 0)
   (%m "cstopb"   :control +rev+ +cstopb+ 0)
   (%m "cread"    :control (logior +sane-set+ +rev+) +cread+ 0)
   (%m "clocal"   :control +rev+ +clocal+ 0)
   (%m "crtscts"  :control +rev+ +crtscts+ 0)

   (%m "ignbrk"   :input (logior +sane-unset+ +rev+) +ignbrk+ 0)
   (%m "brkint"   :input (logior +sane-set+ +rev+) +brkint+ 0)
   (%m "ignpar"   :input +rev+ +ignpar+ 0)
   (%m "parmrk"   :input +rev+ +parmrk+ 0)
   (%m "inpck"    :input +rev+ +inpck+ 0)
   (%m "istrip"   :input +rev+ +istrip+ 0)
   (%m "inlcr"    :input (logior +sane-unset+ +rev+) +inlcr+ 0)
   (%m "igncr"    :input (logior +sane-unset+ +rev+) +igncr+ 0)
   (%m "icrnl"    :input (logior +sane-set+ +rev+) +icrnl+ 0)
   (%m "ixon"     :input +rev+ +ixon+ 0)
   (%m "ixoff"    :input (logior +sane-unset+ +rev+) +ixoff+ 0)
   (%m "tandem"   :input (logior +rev+ +omit+) +ixoff+ 0)
   (%m "iuclc"    :input (logior +sane-unset+ +rev+) +iuclc+ 0)
   (%m "ixany"    :input (logior +sane-unset+ +rev+) +ixany+ 0)
   (%m "imaxbel"  :input (logior +sane-set+ +rev+) +imaxbel+ 0)
   (%m "iutf8"    :input (logior +sane-unset+ +rev+) +iutf8+ 0)

   (%m "opost"    :output (logior +sane-set+ +rev+) +opost+ 0)
   (%m "olcuc"    :output (logior +sane-unset+ +rev+) +olcuc+ 0)
   (%m "ocrnl"    :output (logior +sane-unset+ +rev+) +ocrnl+ 0)
   (%m "onlcr"    :output (logior +sane-set+ +rev+) +onlcr+ 0)
   (%m "onocr"    :output (logior +sane-unset+ +rev+) +onocr+ 0)
   (%m "onlret"   :output (logior +sane-unset+ +rev+) +onlret+ 0)
   (%m "ofill"    :output (logior +sane-unset+ +rev+) +ofill+ 0)
   (%m "ofdel"    :output (logior +sane-unset+ +rev+) +ofdel+ 0)
   (%m "nl1"      :output +sane-unset+ +nl1+ +nldly+)
   (%m "nl0"      :output +sane-set+ +nl0+ +nldly+)
   (%m "cr3"      :output +sane-unset+ +cr3+ +crdly+)
   (%m "cr2"      :output +sane-unset+ +cr2+ +crdly+)
   (%m "cr1"      :output +sane-unset+ +cr1+ +crdly+)
   (%m "cr0"      :output +sane-set+ +cr0+ +crdly+)
   (%m "tab3"     :output +sane-unset+ +tab3+ +tabdly+)
   (%m "tab2"     :output +sane-unset+ +tab2+ +tabdly+)
   (%m "tab1"     :output +sane-unset+ +tab1+ +tabdly+)
   (%m "tab0"     :output +sane-set+ +tab0+ +tabdly+)
   (%m "bs1"      :output +sane-unset+ +bs1+ +bsdly+)
   (%m "bs0"      :output +sane-set+ +bs0+ +bsdly+)
   (%m "vt1"      :output +sane-unset+ +vt1+ +vtdly+)
   (%m "vt0"      :output +sane-set+ +vt0+ +vtdly+)
   (%m "ff1"      :output +sane-unset+ +ff1+ +ffdly+)
   (%m "ff0"      :output +sane-set+ +ff0+ +ffdly+)

   (%m "isig"     :local (logior +sane-set+ +rev+) +isig+ 0)
   (%m "icanon"   :local (logior +sane-set+ +rev+) +icanon+ 0)
   (%m "iexten"   :local (logior +sane-set+ +rev+) +iexten+ 0)
   (%m "echo"     :local (logior +sane-set+ +rev+) +echo+ 0)
   (%m "echoe"    :local (logior +sane-set+ +rev+) +echoe+ 0)
   (%m "crterase" :local (logior +rev+ +omit+) +echoe+ 0)
   (%m "echok"    :local (logior +sane-set+ +rev+) +echok+ 0)
   (%m "echonl"   :local (logior +sane-unset+ +rev+) +echonl+ 0)
   (%m "noflsh"   :local (logior +sane-unset+ +rev+) +noflsh+ 0)
   (%m "xcase"    :local (logior +sane-unset+ +rev+) +xcase+ 0)
   (%m "tostop"   :local (logior +sane-unset+ +rev+) +tostop+ 0)
   (%m "echoprt"  :local (logior +sane-unset+ +rev+) +echoprt+ 0)
   (%m "prterase" :local (logior +rev+ +omit+) +echoprt+ 0)
   (%m "echoctl"  :local (logior +sane-set+ +rev+) +echoctl+ 0)
   (%m "ctlecho"  :local (logior +rev+ +omit+) +echoctl+ 0)
   (%m "echoke"   :local (logior +sane-set+ +rev+) +echoke+ 0)
   (%m "crtkill"  :local (logior +rev+ +omit+) +echoke+ 0)
   (%m "flusho"   :local (logior +sane-unset+ +rev+) +flusho+ 0)
   (%m "extproc"  :local (logior +sane-unset+ +rev+) +extproc+ 0)

   (%m "evenp"    :combination (logior +rev+ +omit+) 0 0)
   (%m "parity"   :combination (logior +rev+ +omit+) 0 0)
   (%m "oddp"     :combination (logior +rev+ +omit+) 0 0)
   (%m "nl"       :combination (logior +rev+ +omit+) 0 0)
   (%m "ek"       :combination +omit+ 0 0)
   (%m "sane"     :combination +omit+ 0 0)
   (%m "cooked"   :combination (logior +rev+ +omit+) 0 0)
   (%m "raw"      :combination (logior +rev+ +omit+) 0 0)
   (%m "pass8"    :combination (logior +rev+ +omit+) 0 0)
   (%m "litout"   :combination (logior +rev+ +omit+) 0 0)
   (%m "cbreak"   :combination (logior +rev+ +omit+) 0 0)
   (%m "decctlq"  :combination (logior +rev+ +omit+) 0 0)
   (%m "tabs"     :combination (logior +rev+ +omit+) 0 0)
   (%m "lcase"    :combination (logior +rev+ +omit+) 0 0)
   (%m "LCASE"    :combination (logior +rev+ +omit+) 0 0)
   (%m "crt"      :combination +omit+ 0 0)
   (%m "dec"      :combination +omit+ 0 0)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct control-entry
    (name "" :type cstring)
    (saneval 0 :type (unsigned-byte 8))
    (offset 0 :type fixnum))

  (defmethod make-load-form ((entry control-entry) &optional environment)
    (make-load-form-saving-slots entry :environment environment))

  (defun %c (name saneval offset)
    (make-control-entry :name name :saneval saneval :offset offset)))

(defparameter *control-info*
  (compile-time-list
   (%c "intr"    +cintr+    +vintr+)
   (%c "quit"    +cquit+    +vquit+)
   (%c "erase"   +cerase+   +verase+)
   (%c "kill"    +ckill+    +vkill+)
   (%c "eof"     +ceof+     +veof+)
   (%c "eol"     +ceol+     +veol+)
   (%c "eol2"    +ceol2+    +veol2+)
   (%c "swtch"   +cswtch+   +vswtc+)
   (%c "start"   +cstart+   +vstart+)
   (%c "stop"    +cstop+    +vstop+)
   (%c "susp"    +csusp+    +vsusp+)
   (%c "rprnt"   +crprnt+   +vreprint+)
   (%c "werase"  +cwerase+  +vwerase+)
   (%c "lnext"   +clnext+   +vlnext+)
   (%c "flush"   +cflusho+  +vdiscard+)
   (%c "discard" +cflusho+  +vdiscard+)
   (%c "min"     1          +vmin+)
   (%c "time"    0          +vtime+)))

(declaim (inline mode-info))
(defun mode-info ()
  "Return the terminal mode descriptor table.
Exposed as a function so callers use a stable accessor rather than coupling
directly to *MODE-INFO* (allowing lazy initialization or filtering)."
  *mode-info*)

(declaim (inline control-info))
(defun control-info ()
  "Return the control character descriptor table.
Exposed as a function so callers use a stable accessor rather than coupling
directly to *CONTROL-INFO* (allowing lazy initialization or filtering)."
  *control-info*)


(defvar *device-fd* 0
  "The descriptor whose window size is shown and set.")
(declaim (type (signed-byte 32) *device-fd*))

(defun set-window-size (rows cols device-name)
  (declare (type (or null (unsigned-byte 32)) rows cols))
  (let ((err (change-window-size *device-fd* rows cols)))
    (when err
      (diag-errno err "~a" (quotef device-name))
      (maybe-exit +exit-failure+))))


;;; Baud speed parsing, control chars, recover

(declaim (ftype (function (string)
                          (values (or null (unsigned-byte 32)) &optional))
                string-to-baud))

(declaim (inline %digits-end))
(defun %digits-end (str start)
  "Return the index of the first non-digit of STR from START."
  (declare (type cstring str)
           (type fixnum start))
  (or (position-if-not (lambda (c) (decimal-digit-char-p c :ascii))
                       str :start start)
      (length str)))

(declaim (inline %ext-baud))
(defun %ext-baud (str start)
  "Return the speed named by \"exta\" or \"extb\" at START of STR, or NIL."
  (declare (type cstring str)
           (type fixnum start))
  (cond ((string= str "exta" :start1 start) 19200)
        ((string= str "extb" :start1 start) 38400)))

(declaim (inline %round-up-p))
(defun %round-up-p (str i val)
  "Return true if VAL should be rounded up, going by the fraction of STR at I."
  (declare (type cstring str)
           (type fixnum i))
  ;; Speeds go up to unsigned long, beyond fixnums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Round half to even.
  (let ((d (digit-char-p (char str i))))
    (or (> d 5)
        (and (= d 5)
             (or (oddp val)
                 (position #\0 str :start (1+ i) :test-not #'char=))))))

(defun %round-baud (str i val)
  "Round VAL according to what STR holds from index I on.  Return NIL if that
is not valid."
  (declare (type cstring str)
           (type fixnum i))
  ;; Speeds go up to unsigned long, beyond fixnums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (length str))
        (frac (1+ i)))
    (cond ((= i len) val)
          ((char/= (char str i) #\.) nil)
          ((= frac len) val)
          ((< (%digits-end str frac) len) nil)
          ((%round-up-p str frac val) (min +ulong-max+ (1+ val)))
          (t val))))

(defun string-to-baud (arg)
  "Parse ARG as a baud rate.  A fraction is rounded half to even.

Also accepts \"exta\" and \"extb\".  Returns an integer, or NIL if invalid."
  ;; Parses numbers up to unsigned long (and beyond, before clamping):
  ;; generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (arg)
    (let ((start (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                                  arg)))
      (cond
        ((or (null start) (char= (char arg start) #\-)) nil)
        ((%ext-baud arg start))
        (t
         (let* ((dstart (if (char= (char arg start) #\+) (1+ start) start))
                (end (%digits-end arg dstart))
                (val (if (< dstart end)
                         (min +ulong-max+
                              (parse-integer arg :start dstart :end end))
                         0))
                (speed (%round-baud arg end val)))
           ;; Linux TERMIOS_SPEED_T_SANE: 32 bits, excluding (speed_t)-1.
           ;; A + has to be followed by a digit, as strtoul has it.
           (and speed (< speed +uint32-max+)
                (not (and (> dstart start) (= dstart end)))
                speed)))))))

(defun %hex-start (str start)
  "Return where the digits of the hex number at START of STR begin, past the +
and 0x that strtoul allows."
  (declare (type cstring str)
           (type fixnum start))
  (let ((i (if (and (< start (length str)) (char= (char str start) #\+))
               (1+ start)
               start)))
    (if (and (< (1+ i) (length str)) (string-equal "0x" str :start2 i
                                                          :end2 (+ i 2)))
        (+ i 2)
        i)))

(defun %parse-hex-token (str start delim-char limit-val)
  "Parse base-16 token at START followed by DELIM-CHAR, or end of string.
Returns (values val next-pos) or (values nil nil)."
  ;; Parses numbers up to unsigned long (and beyond, before clamping):
  ;; generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let* ((len (length str))
           (from (%hex-start str start))
           (end (or (position-if-not #'hex-digit-char-p
                                     str :start (min from len))
                    len))
           (val (and (< from end)
                     (parse-integer str :start from :end end :radix 16))))
      (cond ((or (null val) (> val limit-val)) (values nil nil))
            ((null delim-char)
             (if (= end len) (values val end) (values nil nil)))
            ((and (< end len) (char= (char str end) delim-char))
             (values val (1+ end)))
            (t (values nil nil))))))

(defun recover-mode (arg mode)
  "Parse -g recoverable hex tuple into MODE.

Returns T on success, NIL on invalid format."
  (declare (type termios-buf mode))
  (let ((pos 0)
        (flags (make-array 4 :initial-element 0)))
    (declare (type fixnum pos)
             (type simple-vector flags))
    (dotimes (i 4)
      (multiple-value-bind (val next)
          (%parse-hex-token arg pos #\: +uint32-max+)
        (unless val (return-from recover-mode nil))
        (setf (aref flags i) val
              pos next)))
    (let ((ccs (make-array +nccs+ :element-type '(unsigned-byte 8)
                                  :initial-element 0)))
      (dotimes (i +nccs+)
        (let ((delim (when (< i (1- +nccs+)) #\:)))
          (multiple-value-bind (val next) (%parse-hex-token arg pos delim 255)
            (unless val (return-from recover-mode nil))
            (setf (aref ccs i) val
                  pos next))))
      (setf (tm-iflag mode) (aref flags 0)
            (tm-oflag mode) (aref flags 1)
            (tm-cflag mode) (aref flags 2)
            (tm-lflag mode) (aref flags 3))
      (dotimes (i +nccs+)
        (setf (tm-cc mode i) (aref ccs i)))
      t)))


;;; Mode manipulation & comparison

(declaim (ftype (function (mode-type termios-buf)
                          (values (or null u32) &optional))
                %get-flag))
(defun %get-flag (type mode)
  (declare (type mode-type type)
           (type termios-buf mode))
  (ecase type
    (:control (tm-cflag mode))
    (:input   (tm-iflag mode))
    (:output  (tm-oflag mode))
    (:local   (tm-lflag mode))
    (:combination nil)))

(defun %set-flag (type mode val)
  (declare (type mode-type type)
           (type termios-buf mode)
           (type integer val))
  (ecase type
    (:control (setf (tm-cflag mode) val))
    (:input   (setf (tm-iflag mode) val))
    (:output  (setf (tm-oflag mode) val))
    (:local   (setf (tm-lflag mode) val))))

(defun sane-mode (mode)
  (declare (type termios-buf mode))
  (dolist (ci *control-info*)
    (when (string= (control-entry-name ci) "min")
      (return))
    (setf (tm-cc mode (control-entry-offset ci)) (control-entry-saneval ci)))
  (dolist (mi *mode-info*)
    (let ((flags (mode-entry-flags mi)))
      (cond
        ((logtest flags +sane-set+)
         (let ((cur (the u32 (%get-flag (mode-entry-type mi) mode))))
           (%set-flag (mode-entry-type mi) mode
                      (logior (logandc2 cur (mode-entry-mask mi))
                              (mode-entry-bits mi)))))
        ((logtest flags +sane-unset+)
         (let ((cur (the u32 (%get-flag (mode-entry-type mi) mode))))
           (%set-flag (mode-entry-type mi) mode
                      (logandc2 cur (logior (mode-entry-mask mi)
                                            (mode-entry-bits mi))))))))))

(declaim (inline %changed))
(defun %changed (flags clear set)
  "Return FLAGS with the bits of CLEAR off and then the bits of SET on."
  (declare (type u32 flags)
           (type u32 clear)
           (type u32 set))
  (logior (logandc2 flags clear) set))

(define-modify-macro %change (clear set) %changed
  "Turn off the bits of CLEAR and then turn on the bits of SET in a flag
word.")

(declaim (inline %toggle))
(defun %toggle (flags bits on)
  "Return FLAGS with BITS on if ON is true, else off."
  (declare (type u32 flags)
           (type u32 bits))
  (if on
      (%changed flags 0 bits)
      (%changed flags bits 0)))

(defun %set-parity (mode reversed odd-p)
  "Apply evenp, parity or, with ODD-P, oddp to MODE."
  (declare (type termios-buf mode))
  (cond (reversed
         (%change (tm-cflag mode) (logior +parenb+ +csize+) +cs8+))
        (odd-p
         (%change (tm-cflag mode) +csize+ (logior +cs7+ +parodd+ +parenb+)))
        (t
         (%change (tm-cflag mode) (logior +parodd+ +csize+)
                  (logior +parenb+ +cs7+)))))

(defun %set-nl (mode reversed)
  "Apply nl or -nl to MODE."
  (declare (type termios-buf mode))
  (cond (reversed
         (%change (tm-iflag mode) (logior +inlcr+ +igncr+) +icrnl+)
         (%change (tm-oflag mode) (logior +ocrnl+ +onlret+) +onlcr+))
        (t
         (%change (tm-iflag mode) +icrnl+ 0)
         (%change (tm-oflag mode) +onlcr+ 0))))

(defun %set-pass8 (mode reversed)
  "Apply pass8 or -pass8 to MODE."
  (declare (type termios-buf mode))
  (cond (reversed
         (%change (tm-cflag mode) +csize+ (logior +cs7+ +parenb+))
         (%change (tm-iflag mode) 0 +istrip+))
        (t
         (%change (tm-cflag mode) (logior +parenb+ +csize+) +cs8+)
         (%change (tm-iflag mode) +istrip+ 0))))

(defun %set-litout (mode reversed)
  "Apply litout or -litout to MODE."
  (declare (type termios-buf mode))
  ;; pass8 and its output processing counterpart.
  (%set-pass8 mode reversed)
  (setf (tm-oflag mode) (%toggle (tm-oflag mode) +opost+ reversed)))

(defun %set-cooked (mode)
  "Put MODE into the cooked state."
  (declare (type termios-buf mode)
           ;; VMIN and VTIME differ from VEOF and VEOL on Linux, so the two
           ;; branches that serve systems where they share an index are dead.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%change (tm-iflag mode) 0
           (logior +brkint+ +ignpar+ +istrip+ +icrnl+ +ixon+))
  (%change (tm-oflag mode) 0 +opost+)
  (%change (tm-lflag mode) 0 (logior +isig+ +icanon+))
  (when (= +vmin+ +veof+)
    (setf (tm-cc mode +veof+) +ceof+))
  (when (= +vtime+ +veol+)
    (setf (tm-cc mode +veol+) +ceol+)))

(defun %set-raw (mode)
  "Put MODE into the raw state."
  (declare (type termios-buf mode))
  ;; Matches GNU stty.c (SysV stty raw: zeroes c_iflag, leaves c_cflag and
  ;; ECHO/ECHONL/IEXTEN untouched), intentionally differing from cfmakeraw(3).
  (setf (tm-iflag mode) 0)
  (%change (tm-oflag mode) +opost+ 0)
  (%change (tm-lflag mode) (logior +isig+ +icanon+ +xcase+) 0)
  (setf (tm-cc mode +vmin+) 1
        (tm-cc mode +vtime+) 0))

(defun %set-lcase (mode reversed)
  "Apply lcase or -lcase to MODE."
  (declare (type termios-buf mode))
  (let ((on (not reversed)))
    (setf (tm-lflag mode) (%toggle (tm-lflag mode) +xcase+ on)
          (tm-iflag mode) (%toggle (tm-iflag mode) +iuclc+ on)
          (tm-oflag mode) (%toggle (tm-oflag mode) +olcuc+ on))))

(defun %set-dec (mode)
  "Apply dec to MODE."
  (declare (type termios-buf mode))
  (setf (tm-cc mode +vintr+) 3
        (tm-cc mode +verase+) 127
        (tm-cc mode +vkill+) 21)
  (%change (tm-lflag mode) 0 (logior +echoe+ +echoctl+ +echoke+))
  (%change (tm-iflag mode) +ixany+ 0))

(defun %set-combination (name reversed mode)
  "Apply the combination setting NAME, negated if REVERSED, to MODE."
  (declare (type cstring name)
           (type termios-buf mode))
  (flet ((is (other) (string= name other)))
    (cond
      ((or (is "evenp") (is "parity")) (%set-parity mode reversed nil))
      ((is "oddp") (%set-parity mode reversed t))
      ((is "nl") (%set-nl mode reversed))
      ((is "ek") (setf (tm-cc mode +verase+) +cerase+
                       (tm-cc mode +vkill+) +ckill+))
      ((is "sane") (sane-mode mode))
      ((is "cbreak")
       (setf (tm-lflag mode) (%toggle (tm-lflag mode) +icanon+ reversed)))
      ((is "pass8") (%set-pass8 mode reversed))
      ((is "litout") (%set-litout mode reversed))
      ((is "raw") (if reversed (%set-cooked mode) (%set-raw mode)))
      ((is "cooked") (if reversed (%set-raw mode) (%set-cooked mode)))
      ((is "decctlq")
       (setf (tm-iflag mode) (%toggle (tm-iflag mode) +ixany+ reversed)))
      ((is "tabs")
       (%change (tm-oflag mode) +tabdly+ (if reversed +tab3+ +tab0+)))
      ((or (is "lcase") (is "LCASE")) (%set-lcase mode reversed))
      ((is "crt")
       (%change (tm-lflag mode) 0 (logior +echoe+ +echoctl+ +echoke+)))
      ((is "dec") (%set-dec mode)))))

(defun %set-plain-mode (info reversed mode)
  "Set the bits of the mode INFO in MODE, or clear them if REVERSED."
  (declare (type mode-entry info)
           (type termios-buf mode))
  (let* ((type (mode-entry-type info))
         (mask (mode-entry-mask info))
         (bits (mode-entry-bits info))
         (current (the u32 (%get-flag type mode))))
    (%set-flag type mode
               (if reversed
                   (%changed current (logior mask bits) 0)
                   (%changed current mask bits)))))

(defun set-mode (info reversed mode)
  "Apply the mode INFO to MODE; return false if it cannot be REVERSED."
  (declare (type mode-entry info)
           (type termios-buf mode))
  (cond
    ((and reversed (not (logtest (mode-entry-flags info) +rev+))) nil)
    ((eq (mode-entry-type info) :combination)
     (%set-combination (mode-entry-name info) reversed mode)
     t)
    (t
     (%set-plain-mode info reversed mode)
     t)))

(defun set-control-char (info arg mode)
  (declare (type control-entry info)
           (type termios-buf mode))
  (with-cstrings (arg)
    (let* ((name (control-entry-name info))
           (val (cond
                  ((or (string= name "min") (string= name "time"))
                   (the (unsigned-byte 8) (integer-arg arg 255)))
                  ((<= (length arg) 1)
                   (if (zerop (length arg))
                       0
                       (ldb (byte 8 0) (char-code (char arg 0)))))
                  ((or (string= arg "^-") (string= arg "undef"))
                   +posix-vdisable+)
                  ((char= (char arg 0) #\^)
                   (let ((c1 (char arg 1)))
                     (if (char= c1 #\?)
                         127
                     (logand (ldb (byte 8 0) (char-code c1))
                             (lognot #o140)))))
                  (t
                   (the (unsigned-byte 8) (integer-arg arg 255))))))
      (setf (tm-cc mode (control-entry-offset info)) val))))

(defun %speed-matches-p (mode1 mode2)
  (declare (type termios-buf mode1 mode2))
  (let* ((o1 (tm-ospeed mode1))
         (i1 (let ((x (tm-ispeed mode1))) (if (zerop x) o1 x)))
         (o2 (tm-ospeed mode2))
         (i2 (let ((x (tm-ispeed mode2))) (if (zerop x) o2 x)))
         (c1 (tm-cflag mode1))
         (bits (+ 2
                  (if (logtest c1 +cstopb+) 1 0)
                  (if (logtest c1 +parenb+) 1 0)
                  (let ((cs (logand c1 +csize+)))
                    (cond ((= cs +cs5+) 5)
                          ((= cs +cs6+) 6)
                          ((= cs +cs7+) 7)
                          (t 8))))))
    (flet ((close-enough-p (s1 s2)
             (declare (type u32 s1 s2))
             (or (= s1 s2)
                 (<= (abs (- s1 s2)) (truncate s1 (* bits 4))))))
      (and (close-enough-p o1 o2) (close-enough-p i1 i2)))))

(defun eq-mode (mode1 mode2)
  (declare (type termios-buf mode1 mode2))
  (and (= (tm-iflag mode1) (tm-iflag mode2))
       (= (tm-oflag mode1) (tm-oflag mode2))
       (= (tm-lflag mode1) (tm-lflag mode2))
       (= (tm-line mode1) (tm-line mode2))
       (dotimes (i +nccs+ t)
         (unless (= (tm-cc mode1 i) (tm-cc mode2 i))
           (return nil)))
       (let ((cflag-mask (logand #xFFFFFFFF
                                 (lognot (logior +cbaud+ +cibaud+)))))
         (zerop (logand (logxor (tm-cflag mode1) (tm-cflag mode2))
                        cflag-mask)))
       (%speed-matches-p mode1 mode2)))


;;; Output wrapping & display routines

(declaim (type fixnum *max-col* *current-col*))
(defvar *max-col* 80)
(defvar *current-col* 0)
(defvar *tcsetattr-options* +tcsadrain+)
(declaim (type (or null (unsigned-byte 32)) *last-ibaud* *last-obaud*))
(defvar *last-ibaud* nil)
(defvar *last-obaud* nil)

(defun %wrapf (control &rest args)
  ;; Most mode names are printed as they are, with nothing to format.
  (let* ((str (the simple-string
                   (if (or args (find #\~ (the simple-string control)))
                       (apply #'format nil control args)
                       control)))
         (len (length str)))
    (declare (type fixnum len))
    (when (plusp *current-col*)
      (if (<= (- *max-col* *current-col*) len)
          (progn
            (out-push-byte 10)
            (setf *current-col* 0))
          (progn
            (out-push-byte 32)
            (incf *current-col*))))
    (out-push-string str)
    (incf *current-col* len)))

(defun %visible-cc (ch)
  (declare (type (unsigned-byte 8) ch))
  ;; One short string, without a stream for it.
  (flet ((text (&rest characters)
           (declare (dynamic-extent characters))
           (coerce characters 'simple-string)))
    (cond
      ((= ch +posix-vdisable+) "<undef>")
      ((< ch 32) (text #\^ (code-char (+ ch 64))))
      ((< ch 127) (text (code-char ch)))
      ((= ch 127) "^?")
      ((< ch (+ 128 32)) (text #\M #\- #\^ (code-char (+ (- ch 128) 64))))
      ((< ch (+ 128 127)) (text #\M #\- (code-char (- ch 128))))
      (t "M-^?"))))

(defun %display-speed (mode fancy)
  (declare (type termios-buf mode))
  (let ((is (tm-ispeed mode))
        (os (tm-ospeed mode)))
    (if (or (zerop is) (= is os))
        (%wrapf (if fancy "speed ~d baud;" "~d~%") os)
        (%wrapf (if fancy "ispeed ~d baud; ospeed ~d baud;" "~d ~d~%") is os))
    (unless fancy
      (setf *current-col* 0))))

(defun %display-window-size (fancy device-name)
  (multiple-value-bind (rows cols err) (get-window-size *device-fd*)
    (if err
        (progn
          (unless (= err +einval+)
            (out-flush)
            (diag-errno err "~a" (quotef device-name))
            (maybe-exit +exit-failure+))
          (unless fancy
            (out-flush)
            (diag "~a: no size information for this device"
                  (quotef device-name))
            (maybe-exit +exit-failure+)))
        (progn
          (%wrapf (if fancy "rows ~d; columns ~d;" "~d ~d~%") rows cols)
          (unless fancy
            (setf *current-col* 0))))))

(declaim (inline %end-line))
(defun %end-line ()
  "End the line of settings being written."
  (out-push-byte 10)
  (setf *current-col* 0))

(defun %print-control-chars (mode changed-only)
  "Print the control characters of MODE, and return true if any was printed.
If CHANGED-ONLY is true, print only those that are not at their sane value."
  (declare (type termios-buf mode))
  (let ((printed nil))
    (dolist (ci *control-info* printed)
      (let ((name (control-entry-name ci)))
        (when (string= name "min")
          (return printed))
        (let ((value (tm-cc mode (control-entry-offset ci))))
          (when (and (string/= name "flush")
                     (or (not changed-only)
                         (/= value (control-entry-saneval ci))))
            (setf printed t)
            (%wrapf "~a = ~a;" name (%visible-cc value))))))))

(defun %print-flag (mi mode changed-only)
  "Print the flag MI as MODE has it, if it is to be shown; return true if it
was.  CHANGED-ONLY shows only what differs from sane."
  (declare (type mode-entry mi)
           (type termios-buf mode))
  (let* ((flags (mode-entry-flags mi))
         (value (the u32 (%get-flag (mode-entry-type mi) mode)))
         (mask (if (zerop (mode-entry-mask mi))
                   (mode-entry-bits mi)
                   (mode-entry-mask mi)))
         (on (= (logand value mask) (mode-entry-bits mi)))
         (differs (if on +sane-unset+ (logior +sane-set+ +rev+))))
    (when (if changed-only
              (if on
                  (logtest flags differs)
                  (= (logand flags differs) differs))
              (or on (logtest flags +rev+)))
      (%wrapf (if on "~a" "-~a") (mode-entry-name mi))
      t)))

(defun %print-flags (mode changed-only)
  "Print the flags of MODE, with a line or more for each kind.  If CHANGED-ONLY
is true, print only those that differ from sane."
  (declare (type termios-buf mode))
  (let ((type :control)
        (printed nil))
    (dolist (mi *mode-info*)
      (unless (or (logtest (mode-entry-flags mi) +omit+)
                  (eq (mode-entry-type mi) :combination))
        (unless (eq (mode-entry-type mi) type)
          (when (or printed (not changed-only))
            (%end-line)
            (setf printed nil))
          (setf type (mode-entry-type mi)))
        (when (%print-flag mi mode changed-only)
          (setf printed t))))
    (when (or printed (not changed-only))
      (%end-line))
    (setf *current-col* 0)))

(defun %display-changed (mode)
  (declare (type termios-buf mode))
  (%display-speed mode t)
  #+linux (%wrapf "line = ~d;" (tm-line mode))
  (%end-line)
  (let ((printed (%print-control-chars mode t)))
    (cond ((zerop (logand (tm-lflag mode) +icanon+))
           (%wrapf "min = ~d; time = ~d;~%"
                   (tm-cc mode +vmin+) (tm-cc mode +vtime+)))
          (printed (out-push-byte 10)))
    (setf *current-col* 0))
  (%print-flags mode t))

(defun %display-all (mode device-name)
  (declare (type termios-buf mode))
  (%display-speed mode t)
  (%display-window-size t device-name)
  #+linux (%wrapf "line = ~d;" (tm-line mode))
  (%end-line)
  (%print-control-chars mode nil)
  (%wrapf "min = ~d; time = ~d;" (tm-cc mode +vmin+) (tm-cc mode +vtime+))
  (when (/= *current-col* 0)
    (out-push-byte 10))
  (setf *current-col* 0)
  (%print-flags mode nil))

(defun %display-recoverable (mode)
  (declare (type termios-buf mode))
  (out-push-string
   (format nil "~(~x:~x:~x:~x~{:~x~}~)"
           (tm-iflag mode) (tm-oflag mode) (tm-cflag mode) (tm-lflag mode)
           (loop for i below +nccs+ collect (tm-cc mode i))))
  (out-push-byte 10))

(defun display-settings (output-type mode device-name)
  (declare (type termios-buf mode))
  (setf *max-col* (screen-columns)
        *current-col* 0)
  (ecase output-type
    (:changed (%display-changed mode))
    (:all (%display-all mode device-name))
    (:recoverable (%display-recoverable mode))))


;;; Settings validator & applier

(defun %find-mode (name)
  (with-cstrings (name)
    (find name (the list *mode-info*) :key #'mode-entry-name :test #'string=)))

(defun %find-control (name)
  (with-cstrings (name)
    (find name (the list *control-info*)
          :key #'control-entry-name :test #'string=)))

(defun %usage-fail (control &rest args)
  "Complain, point to --help and fail.  We cannot use PROGRAM-USAGE-FAILURE
here, because it exits even when a library caller asked for a condition."
  (out-flush)
  (apply #'diag control args)
  (write-try-help *invocation-name*)
  (maybe-exit +exit-failure+))

(defun %set-speed (kind arg baud mode)
  (declare (type u32 baud)
           (type termios-buf mode))
  (when (or (eq kind :input) (eq kind :both))
    (setf *last-ibaud* baud)
    (unless (set-tm-ispeed mode baud)
      (out-flush)
      (diag "unsupported ispeed ~a" (quote-arg arg))
      (maybe-exit +exit-failure+)))
  (when (or (eq kind :output) (eq kind :both))
    (setf *last-obaud* baud)
    (unless (set-tm-ospeed mode baud)
      (out-flush)
      (diag "unsupported ospeed ~a" (quote-arg arg))
      (maybe-exit +exit-failure+))))

(defun %require-next (settings k name)
  "Return the argument after index K of SETTINGS, which NAME needs."
  (declare (type simple-vector settings)
           (type fixnum k))
  (when (or (= k (1- (length settings)))
            (null (aref settings (1+ k))))
    (%usage-fail "missing argument to ~a" (quote-arg name)))
  (cstr (aref settings (1+ k))))

(defun %apply-mode (info reversed raw mode)
  "Apply the mode INFO, given on the command line as RAW, to MODE."
  (declare (type mode-entry info)
           (type termios-buf mode))
  (unless (set-mode info reversed mode)
    (%usage-fail "invalid argument ~a" (quote-arg raw)))
  t)

(defun %apply-one-speed (kind name value checking-p mode)
  "Set the KIND speed from the setting NAME and VALUE.  Return true if MODE
must be written."
  (declare (type cstring value)
           (type termios-buf mode))
  (let ((baud (string-to-baud value)))
    (unless baud
      (%usage-fail "invalid ~a ~a" name (quote-arg value)))
    (%set-speed kind value baud mode))
  (not checking-p))

(defun %apply-line (value mode)
  "Set the line discipline of MODE to the number VALUE."
  (declare (type cstring value)
           (type termios-buf mode))
  ;; The number is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((line (integer-arg value +ulong-max+)))
    (when (> line 255)
      (diag-errno +eoverflow+ "invalid line discipline ~a" (quote-arg value)))
    (setf (tm-line mode) (ldb (byte 8 0) line))
    t))

(declaim (inline %takes-value-p))
(defun %takes-value-p (name)
  "Return true if the setting NAME is followed by a value."
  (declare (type cstring name))
  (member name '("ispeed" "ospeed" "rows" "cols" "columns" "line")
          :test #'string=))

(defun %apply-valued (name value checking-p device-name mode)
  "Apply the setting NAME with VALUE.  Return true if MODE must be written."
  (declare (type cstring name)
           (type cstring value)
           (type termios-buf mode))
  ;; Window sizes are passed on as generic integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((is (other) (string= name other))
         (size () (integer-arg value +int-max+)))
    (cond
      ((is "ispeed")
       (%apply-one-speed :input "ispeed" value checking-p mode))
      ((is "ospeed")
       (%apply-one-speed :output "ospeed" value checking-p mode))
      ((is "line") (%apply-line value mode))
      (checking-p nil)
      ((is "rows") (set-window-size (size) nil device-name) nil)
      (t (set-window-size nil (size) device-name) nil))))

(defun %apply-word (arg checking-p device-name mode)
  "Apply ARG, which is not a mode or control name.  Return true if MODE must be
written."
  (declare (type cstring arg)
           (type termios-buf mode))
  (cond
    ((string= arg "size")
     (unless checking-p
       (setf *max-col* (screen-columns)
             *current-col* 0)
       (%display-window-size nil device-name))
     nil)
    ((string= arg "speed")
     (unless checking-p
       (setf *max-col* (screen-columns))
       (%display-speed mode nil))
     nil)
    (t
     (let ((baud (string-to-baud arg)))
       (cond
         (baud
          (%set-speed :both arg baud mode)
          (not checking-p))
         ((recover-mode arg mode) t)
         (t
          (%usage-fail "invalid argument ~a" (quote-arg arg))
          nil))))))

(defun %apply-setting (settings k checking-p device-name mode)
  "Apply the setting at index K of SETTINGS to MODE.

Returns whether MODE must be written, and how many elements were used."
  (declare (type simple-vector settings)
           (type fixnum k)
           (type termios-buf mode))
  (let* ((raw (cstr (aref settings k)))
         (reversed (and (plusp (length raw)) (char= (char raw 0) #\-)))
         (arg (if reversed (subseq raw 1) raw))
         (info nil)
         (control nil))
    (cond
      ((string= arg "drain")
       (setf *tcsetattr-options* (if reversed +tcsanow+ +tcsadrain+))
       (values nil 1))
      ((setf info (%find-mode arg))
       (values (%apply-mode info reversed raw mode) 1))
      (reversed
       (%usage-fail "invalid argument ~a" (quote-arg raw))
       (values nil 1))
      ((setf control (%find-control arg))
       (set-control-char control (%require-next settings k arg) mode)
       (values t 2))
      ((%takes-value-p arg)
       (values (%apply-valued arg (%require-next settings k arg)
                              checking-p device-name mode)
               2))
      (t
       (values (%apply-word arg checking-p device-name mode) 1)))))

(defun %check-speed-symmetry (mode)
  "Fail if MODE could not take both the input and the output speed that were
asked for."
  (declare (type termios-buf mode))
  (when (and *last-ibaud* *last-obaud*
             (or (/= (tm-ispeed mode) *last-ibaud*)
                 (/= (tm-ospeed mode) *last-obaud*)))
    (diag "asymmetric input (~d), output (~d) speeds not supported"
          *last-ibaud* *last-obaud*)
    (maybe-exit +exit-failure+)))

(defun apply-settings (checking-p device-name settings-vec mode)
  "Apply SETTINGS-VEC to MODE. Returns T if tcsetattr is required."
  (declare (type simple-vector settings-vec)
           (type termios-buf mode))
  (setf *last-ibaud* nil
        *last-obaud* nil)
  (loop with required = nil
        with k of-type fixnum = 0
        while (< k (length settings-vec))
        do (if (aref settings-vec k)
               (multiple-value-bind (needed used)
                   (%apply-setting settings-vec k checking-p device-name mode)
                 (when needed
                   (setf required t))
                 (incf k (the (integer 1 2) used)))
               (incf k))
        finally (when checking-p
                  (%check-speed-symmetry mode))
                (return required)))

;;; api.cl ends here
