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

;;; Signal translation (operand2sig / sig2str), dtotimespec, timer setup, and
;;; fork/sigwaitinfo/waitpid process supervision for timeout.

;;; Code:

(in-package :timeout.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +time-t-max+ 9223372036854775807)
(defconstant +time-t-min+ -9223372036854775808)
(defconstant +uint-max+ #xffffffff)

(deftype byte-buffer () '(simple-array (unsigned-byte 8) (*)))

(declaim (inline %byte-buffer))
(defun %byte-buffer (size)
  (declare (type (integer 0 4096) size))
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

;;; Linux x86_64 signals from gnulib sig2str.c & coreutils term-sig.h

(defparameter *signal-table*
  '((1 . "HUP")   (2 . "INT")    (3 . "QUIT")  (4 . "ILL")     (5 . "TRAP")
    (6 . "ABRT")  (8 . "FPE")    (9 . "KILL")  (11 . "SEGV")   (7 . "BUS")
    (13 . "PIPE") (14 . "ALRM")  (15 . "TERM") (10 . "USR1")   (12 . "USR2")
    (17 . "CHLD") (23 . "URG")   (19 . "STOP") (20 . "TSTP")   (18 . "CONT")
    (21 . "TTIN") (22 . "TTOU")  (31 . "SYS")  (29 . "POLL")   (26 . "VTALRM")
    (27 . "PROF") (24 . "XCPU")  (25 . "XFSZ") (6 . "IOT")     (17 . "CLD")
    (30 . "PWR")  (28 . "WINCH") (29 . "IO")   (16 . "STKFLT") (0 . "EXIT")))

(defparameter *term-sigs*
  '(14 2 3 1 15 13 10 12 4 5 6 7 8 11 24 25 31 26 27 29 30 16))

(defun %numeric-sig (operand)
  "Signal number written in digits, as a number or a wait status, or -1."
  (declare (type cstring operand))
  ;; Signal numbers are parsed from arbitrary-length digit strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (val end) (parse-integer operand :junk-allowed t)
    (if (and val
             (= end (length operand))
             (typep val '(integer 0 #x7fffffffffffffff)))
        (logand val (if (>= val #xff) #xff #x7f))
        -1)))

(defun %ascii-upcase (string)
  "STRING with the letters a to z in upper case."
  (declare (type cstring string))
  ;; The result is built by the generic MAP.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (map 'string (lambda (c)
                 (if (char<= #\a c #\z)
                     (code-char (- (char-code c) 32))
                     c))
       string))

(defun %listed-sig (name)
  "Number of the signal NAME in the table or written in digits, or NIL."
  ;; Names and numbers are of unknown length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((car (rassoc name *signal-table* :test #'string=)))
        ((and (plusp (length name))
              (every #'c-isdigit-p name))
         (let ((v (parse-integer name)))
           (and (<= v +signum-bound+) v)))))

(defun %rt-offset-sig (name base low high)
  "BASE plus the signed offset after the five letters of NAME, if the offset
is within LOW and HIGH."
  ;; Offsets are parsed from arbitrary-length digit strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (length name)))
    (cond ((= len 5) base)
          ((and (find (char name 5) "+-")
                (>= len 7)
                (loop for i from 6 below len
                      always (c-isdigit-p (char name i))))
           (let ((offset (parse-integer name :start 5)))
             (and (<= low offset high)
                  (+ base offset)))))))

(defun %realtime-sig (name)
  "Number of the real-time signal NAME, such as RTMIN+2, or NIL."
  ;; The signal numbers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rtmin (%sigrtmin))
        (rtmax (%sigrtmax)))
    (flet ((prefix-p (prefix)
             (and (>= (length name) 5)
                  (string= name prefix :end1 5))))
      (cond ((and (> rtmin 0) (prefix-p "RTMIN"))
             (%rt-offset-sig name rtmin 0 (- rtmax rtmin)))
            ((and (> rtmax 0) (prefix-p "RTMAX"))
             (%rt-offset-sig name rtmax (- rtmin rtmax) 0))))))

(defun %named-sig (operand)
  "Signal number of the name OPERAND, with or without SIG, or -1."
  (declare (type cstring operand))
  ;; The signal number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (%ascii-upcase operand)))
    (or (%listed-sig name)
        (%realtime-sig name)
        (and (>= (length name) 3)
             (string= name "SIG" :end1 3)
             (let ((short (subseq name 3)))
               (or (%listed-sig short)
                   (%realtime-sig short))))
        -1)))

(defun operand-to-sig (operand)
  "Signal number [0..64] meant by OPERAND, or NIL after a diagnostic."
  ;; The signal number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (operand)
    (let ((sig (if (and (plusp (length operand))
                        (c-isdigit-p (char operand 0)))
                   (%numeric-sig operand)
                   (%named-sig operand))))
      (if (<= 0 sig +signum-bound+)
          sig
          (progn
            (diag "~a: invalid signal" (quote-arg operand))
            nil)))))

(defun sig-to-str (sig)
  "Convert SIG to display name matching timeout.c
 (0 -> \"0\", named, or RTMIN+N/RTMAX-N)."
  ;; Signal names come from a table and from formatted numbers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (zerop sig)
    (return-from sig-to-str "0"))
  (let ((entry (assoc sig *signal-table*)))
    (when entry
      (return-from sig-to-str (cdr entry))))
  (let ((rtmin (%sigrtmin))
        (rtmax (%sigrtmax)))
    (cond
      ((and (<= rtmin sig) (<= sig rtmax))
       (let* ((mid (+ rtmin (truncate (- rtmax rtmin) 2)))
              (base (if (<= sig mid) rtmin rtmax))
              (prefix (if (<= sig mid) "RTMIN" "RTMAX"))
              (delta (- sig base)))
         (if (zerop delta)
             prefix
             (format nil "~a~@d" prefix delta))))
      (t (format nil "~d" sig)))))


;;; Duration to timespec

(defun dtotimespec (sec)
  "Convert non-negative double SEC to (values tv_sec tv_nsec), rounding up."
  ;; The seconds are returned as boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-int:with-float-traps-masked (:overflow :underflow :invalid
                                             :divide-by-zero :inexact)
    (cond
      ((not (< (float +time-t-min+ 0.0d0) sec))
       (values +time-t-min+ 0))
      ((not (< sec 9223372036854775808.0d0))
       (values +time-t-max+ 999999999))
      (t
       (let* ((s (truncate sec))
              (frac (* 1000000000.0d0 (- sec (float s 0.0d0))))
              (ns (truncate frac)))
         (when (< (float ns 0.0d0) frac)
           (incf ns))
         (incf s (floor ns 1000000000))
         (setf ns (mod ns 1000000000))
         (values s ns))))))


;;; Signal setup & process monitoring

(sb-alien:define-alien-callable
    %noop-sig-handler sb-alien:void ((sig sb-alien:int))
  (progn sig (values)))

(defun %get-sig-handler (sig sa-buf)
  ;; Handler addresses are unsigned words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:with-pinned-objects (sa-buf)
    (clear-errno)
    ;; Some signals cannot be asked about; the buffer is then left as it was.
    (if (zerop (%sigaction sig (sb-sys:int-sap 0) (sb-sys:vector-sap sa-buf)))
        (sb-sys:sap-ref-64 (sb-sys:vector-sap sa-buf) 0)
        0)))

(defun %sig-needs-handling-p (sig term-signal sa-buf)
  ;; Handler addresses are unsigned words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (= sig sb-posix:sigalrm)
      (= sig term-signal)
      (/= (%get-sig-handler sig sa-buf) 1)))

(defun %write-i64 (buf off val)
  ;; The value is a signed word.
  (declare (type byte-buffer buf)
           (type (integer 0 24) off)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:with-pinned-objects (buf)
    (setf (sb-sys:signed-sap-ref-64 (sb-sys:vector-sap buf) off) val)))

(declaim (inline %timer-id))
(defun %timer-id (timerid-buf)
  "Return the timer stored in TIMERID-BUF, which has to be pinned."
  (declare (type byte-buffer timerid-buf))
  ;; The timer id is a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:sap-ref-sap (sb-sys:vector-sap timerid-buf) 0))

(declaim (inline %create-timer))
(defun %create-timer (timerid-buf warn-p)
  "Create a realtime timer in the pinned TIMERID-BUF; true on success."
  (declare (type byte-buffer timerid-buf))
  (clear-errno)
  (or (= (%timer-create +clock-realtime+ (sb-sys:int-sap 0)
                        (sb-sys:vector-sap timerid-buf))
         0)
      (progn
        (when (and warn-p (/= (errno) sb-posix:enosys))
          (diag-errno (errno) "warning: timer_create"))
        nil)))

(declaim (inline %start-timer))
(defun %start-timer (timerid-buf its-buf warn-p)
  "Start the timer with the pinned ITS-BUF; delete it if that fails."
  (declare (type byte-buffer timerid-buf its-buf))
  ;; The timer id is a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (clear-errno)
  (or (= (%timer-settime (%timer-id timerid-buf) 0
                         (sb-sys:vector-sap its-buf) (sb-sys:int-sap 0))
         0)
      (progn
        (when warn-p
          (diag-errno (errno) "warning: timer_settime"))
        (%timer-delete (%timer-id timerid-buf))
        nil)))

(defun %arm-posix-timer (duration timerid-buf its-buf warn-p)
  "Arm a POSIX timer for DURATION seconds; return true if that worked."
  (declare (type byte-buffer timerid-buf its-buf))
  ;; Timer structures are raw buffers; durations are doubles.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (sec nsec) (dtotimespec duration)
    (fill its-buf 0)
    (%write-i64 its-buf 16 sec)
    (%write-i64 its-buf 24 nsec))
  (sb-sys:with-pinned-objects (timerid-buf its-buf)
    (and (%create-timer timerid-buf warn-p)
         (%start-timer timerid-buf its-buf warn-p))))

(declaim (inline %alarm-seconds))
(defun %alarm-seconds (duration)
  "Return DURATION in whole seconds, rounded up, as alarm(3) takes it."
  (declare (type double-float duration))
  ;; Durations are doubles.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (<= (float +uint-max+ 0.0d0) duration)
      +uint-max+
      (let ((whole (truncate duration)))
        (+ whole (if (< (float whole 0.0d0) duration) 1 0)))))

(defun %set-timeout (duration timerid-buf its-buf warn-p)
  "Have SIGALRM sent after DURATION seconds.  True if a timer was made, which
TIMERID-BUF then holds."
  ;; Durations are doubles.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (%arm-posix-timer duration timerid-buf its-buf warn-p)
      ;; Fallback to alarm(3)
      (sb-int:with-float-traps-masked
          (:overflow :underflow :invalid :divide-by-zero :inexact)
        (sb-posix:alarm (%alarm-seconds duration))
        nil)))

(defun %send-sig (where sig wsap tmp-set)
  ;; Signal sets are raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (= where 0)
    (%signal sig (sb-sys:int-sap 1))
    (when (plusp sig)
      (%sigdelset wsap sig)
      (sb-sys:with-pinned-objects (tmp-set)
        (let ((tsap (sb-sys:vector-sap tmp-set)))
          (%sigemptyset tsap)
          (%sigaddset tsap sig)
          (%sigprocmask +sig-unblock+ tsap (sb-sys:int-sap 0))))))
  (handler-case (sb-posix:kill where sig)
    (sb-posix:syscall-error ())))

(defun %disable-core-dumps ()
  (clear-errno)
  (when (= (%prctl2 +pr-set-dumpable+ 0) 0)
    (return-from %disable-core-dumps t))
  ;; struct rlimit: no core of any size.
  (sb-alien:with-alien ((limit (array sb-alien:unsigned-long 2)))
    (setf (sb-alien:deref limit 0) 0
          (sb-alien:deref limit 1) 0)
    (clear-errno)
    (when (= (%setrlimit +rlimit-core+ (sb-alien:alien-sap limit)) 0)
      (return-from %disable-core-dumps t)))
  (diag-errno (errno) "warning: disabling core dumps failed")
  nil)

;;; The monitoring process and its child

;; The kill-after double is boxed by its accessors.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (monitor (:constructor %make-monitor) (:copier nil))
    "Settings and signal buffers of one supervised command."
    (command "" :type string)
    (term-signal 15 :type fixnum)
    (kill-after 0.0d0 :type double-float)
    (foreground-p nil :type boolean)
    (preserve-status-p nil :type boolean)
    (verbose-p nil :type boolean)
    (pid -1 :type fixnum)
    (timed-out-p nil :type boolean)
    (sa-buf (%byte-buffer +sizeof-sigaction+) :type byte-buffer)
    (wait-set (%byte-buffer +sizeof-sigset+)  :type byte-buffer)
    (orig-set (%byte-buffer +sizeof-sigset+)  :type byte-buffer)
    (tmp-set (%byte-buffer +sizeof-sigset+)   :type byte-buffer)
    (siginfo (%byte-buffer +sizeof-siginfo+)  :type byte-buffer)
    (timerid (%byte-buffer 8) :type byte-buffer)
    ;; Every timer made, to be deleted once the command has ended.
    (timers nil :type list)
    (itimerspec (%byte-buffer +sizeof-itimerspec+) :type byte-buffer)))

(declaim (inline %default-signal %ignore-signal))
(defun %default-signal (sig)
  (%signal sig (sb-sys:int-sap 0))
  (values))

(defun %ignore-signal (sig)
  (%signal sig (sb-sys:int-sap 1))
  (values))

(declaim (inline %unblock-signal))
(defun %unblock-signal (sig set-buf)
  "Unblock SIG, using SET-BUF as scratch; the sigprocmask result."
  (declare (type byte-buffer set-buf))
  (sb-sys:with-pinned-objects (set-buf)
    (let ((set (sb-sys:vector-sap set-buf)))
      (%sigemptyset set)
      (%sigaddset set sig)
      (%sigprocmask +sig-unblock+ set (sb-sys:int-sap 0)))))

;; A handler with SA_RESTART makes the kernel queue SIGCHLD even when it was
;; inherited as ignored, as after `trap "" CHLD`.
(declaim (inline %install-chld-handler))
(defun %install-chld-handler (sa-buf)
  "Give SIGCHLD a handler that does nothing."
  (declare (type byte-buffer sa-buf))
  ;; The callable's address is an unsigned word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((handler (sb-alien:alien-sap
                  (sb-alien:alien-callable-function '%noop-sig-handler))))
    (sb-sys:with-pinned-objects (sa-buf)
      (let ((sap (sb-sys:vector-sap sa-buf)))
        (setf (sb-sys:sap-ref-64 sap 0) (sb-sys:sap-int handler))
        (%sigemptyset (sb-sys:sap+ sap 8))
        (setf (sb-sys:signed-sap-ref-32 sap 136) +sa-restart+)
        (%sigaction sb-posix:sigchld sap (sb-sys:int-sap 0))))))

(declaim (inline %fill-wait-set))
(defun %fill-wait-set (m)
  "Put in M's wait set every signal the monitor has to wait for."
  (declare (type monitor m))
  (let ((wait-set (monitor-wait-set m))
        (sa-buf (monitor-sa-buf m))
        (term (monitor-term-signal m))
        (rtmin (%sigrtmin))
        (rtmax (%sigrtmax)))
    (sb-sys:with-pinned-objects (wait-set)
      (let ((set (sb-sys:vector-sap wait-set)))
        (%sigemptyset set)
        (dolist (s *term-sigs*)
          (when (%sig-needs-handling-p s term sa-buf)
            (%sigaddset set s)))
        (when (<= 1 rtmin rtmax)
          (loop for s from rtmin to rtmax
                when (%sig-needs-handling-p s term sa-buf)
                  do (%sigaddset set s)))
        (%sigaddset set term)
        (%sigaddset set sb-posix:sigchld)))))

(declaim (inline %block-wait-set))
(defun %block-wait-set (m)
  "Block M's waited signals, remembering the previous mask."
  (declare (type monitor m))
  (let ((wait-set (monitor-wait-set m))
        (orig-set (monitor-orig-set m)))
    (sb-sys:with-pinned-objects (wait-set orig-set)
      (clear-errno)
      (unless (zerop (%sigprocmask +sig-block+
                                   (sb-sys:vector-sap wait-set)
                                   (sb-sys:vector-sap orig-set)))
        (diag-errno (errno) "warning: sigprocmask")))))

(defparameter *sbcl-sigs* '(4 5 7 8 11 12)
  "ILL, TRAP, BUS, FPE, SEGV and USR2, whose handlers SBCL itself relies on.")

(defun %restore-ignored-signals ()
  "SBCL puts handlers of its own in place when it starts.  Ignore again those
signals that were inherited as ignored, which GNU timeout leaves alone."
  (dolist (sig *term-sigs*)
    (when (and (/= sig sb-posix:sigalrm)
               (not (member sig *sbcl-sigs*))
               (ignored-at-start-p sig))
      (%ignore-signal sig))))

(declaim (inline %prepare-signals))
(defun %prepare-signals (m)
  "Set up the monitor's signal handlers and mask before forking."
  (declare (type monitor m))
  (%install-chld-handler (monitor-sa-buf m))
  (dolist (sig (list sb-posix:sigchld sb-posix:sigalrm))
    (unless (zerop (%unblock-signal sig (monitor-tmp-set m)))
      (diag-errno (errno) "warning: sigprocmask")))
  ;; The monitor ignores the tty stop signals.
  (%ignore-signal sb-posix:sigttin)
  (%ignore-signal sb-posix:sigttou)
  (%restore-ignored-signals)
  (%fill-wait-set m)
  (%block-wait-set m))

(declaim (inline %fork))
(defun %fork ()
  "The pid from fork and 0, or -1 and the errno."
  (handler-case (values (sb-posix:fork) 0)
    (sb-posix:syscall-error (e)
      (values -1 (sb-posix:syscall-errno e)))))

(declaim (inline %reset-child-signals))
(defun %reset-child-signals (m)
  "Undo caught handlers, keeping ignored ones, then restore the mask."
  (declare (type monitor m))
  ;; Handler addresses are unsigned words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((term (monitor-term-signal m))
        (orig-set (monitor-orig-set m)))
    (dolist (s *term-sigs*)
      (when (> (%get-sig-handler s (monitor-sa-buf m)) 1)
        (%default-signal s)))
    (when (plusp term)
      (%default-signal term))
    (%default-signal sb-posix:sigalrm)
    (%default-signal sb-posix:sigchld)
    (%default-signal sb-posix:sigttin)
    (%default-signal sb-posix:sigttou)
    (sb-sys:with-pinned-objects (orig-set)
      (unless (zerop (%sigprocmask +sig-setmask+
                                   (sb-sys:vector-sap orig-set)
                                   (sb-sys:int-sap 0)))
        (diag-errno (errno) "child failed to reset signal mask")
        (sb-posix:_exit +exit-canceled+)))))

(defun %run-child (m parent-pid c-argv)
  "In the forked child: execute M's command, or exit."
  (declare (type monitor m)
           (type fixnum parent-pid))
  ;; The argument vector is a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%prctl2 +pr-set-pdeathsig+ (monitor-term-signal m))
  (unless (= (sb-posix:getppid) parent-pid)
    (sb-posix:_exit +exit-canceled+))
  (%reset-child-signals m)
  (clear-errno)
  (%execvp (monitor-command m) c-argv)
  (let ((err (errno)))
    (diag-errno err "failed to run command ~a"
                (quote-arg (monitor-command m)))
    (sb-posix:_exit (if (= err sb-posix:enoent)
                        +exit-enoent+
                        +exit-cannot-invoke+))))

(declaim (inline %arm-timer))
(defun %arm-timer (m duration warn-p)
  "Have SIGALRM sent to the monitor after DURATION seconds."
  (declare (type monitor m)
           (type double-float duration))
  (when (%set-timeout duration (monitor-timerid m) (monitor-itimerspec m)
                      warn-p)
    (let ((timerid (monitor-timerid m)))
      (sb-sys:with-pinned-objects (timerid)
        (push (%timer-id timerid) (monitor-timers m))))))

(defun %delete-timers (m)
  "Delete M's timers, so that none fires once we are done with the command."
  (declare (type monitor m))
  ;; The timer ids are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (dolist (timer (monitor-timers m))
    (%timer-delete timer))
  (setf (monitor-timers m) nil))

(declaim (inline %signal-command))
(defun %signal-command (m sig)
  "Send SIG to the command, and to its group unless in the foreground."
  (declare (type monitor m)
           (type fixnum sig))
  ;; The signal set is passed on as a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tmp-set (monitor-tmp-set m))
        (wait-set (monitor-wait-set m)))
    (sb-sys:with-pinned-objects (wait-set)
      (let ((set (sb-sys:vector-sap wait-set)))
        (%send-sig (monitor-pid m) sig set tmp-set)
        (unless (monitor-foreground-p m)
          (%send-sig 0 sig set tmp-set)
          (unless (or (= sig sb-posix:sigkill) (= sig sb-posix:sigcont))
            (%send-sig (monitor-pid m) sb-posix:sigcont set tmp-set)
            (%send-sig 0 sb-posix:sigcont set tmp-set)))))))

(defun %handle-signal (m sig)
  "Act on SIG received by the monitor: pass it on to the command."
  (declare (type monitor m)
           (type fixnum sig))
  ;; The kill-after duration is passed boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((send sig))
    (declare (type fixnum send))
    (when (= sig sb-posix:sigalrm)
      (setf (monitor-timed-out-p m) t
            send (monitor-term-signal m)))
    (when (plusp (monitor-kill-after m))
      (setf (monitor-term-signal m) sb-posix:sigkill)
      (%arm-timer m (monitor-kill-after m) nil)
      (setf (monitor-kill-after m) 0.0d0))
    (when (monitor-verbose-p m)
      (diag "sending signal ~a to command ~a"
            (sig-to-str send)
            (quote-arg (monitor-command m))))
    (%signal-command m send)))

(declaim (inline %poll-child))
(defun %poll-child (pid)
  "waitpid without blocking: its result, the status and the errno."
  (declare (type fixnum pid))
  (handler-case (multiple-value-bind (result status)
                    (sb-posix:waitpid pid sb-posix:wnohang)
                  (values result status 0))
    (sb-posix:syscall-error (e)
      (values -1 0 (sb-posix:syscall-errno e)))))

(defun %wait-for-child (m)
  "Handle signals until the command ends; the values of %POLL-CHILD."
  (declare (type monitor m))
  ;; The signal set and siginfo are raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((wait-set (monitor-wait-set m))
        (siginfo (monitor-siginfo m)))
    (sb-sys:with-pinned-objects (wait-set siginfo)
      (loop
        (multiple-value-bind (result status err) (%poll-child (monitor-pid m))
          (unless (eql result 0)
            (return (values result status err))))
        (clear-errno)
        (let ((sig (%sigwaitinfo (sb-sys:vector-sap wait-set)
                                 (sb-sys:vector-sap siginfo))))
          (cond ((< sig 0)
                 ;; Only an interrupted wait is worth trying again.
                 (let ((e (errno)))
                   (unless (= e sb-posix:eintr)
                     (return (values -1 0 e)))))
                ((and (> sig 0) (/= sig sb-posix:sigchld))
                 (%handle-signal m sig))))))))

(declaim (inline %die-by-signal))
(defun %die-by-signal (m sig)
  "Raise SIG on the monitor itself, so its parent sees the same death."
  (declare (type monitor m)
           (type fixnum sig))
  (%default-signal sig)
  (%unblock-signal sig (monitor-tmp-set m))
  (%raise sig))

(declaim (inline %signaled-status))
(defun %signaled-status (m sig core-dumped-p)
  "Exit status for a command killed by SIG."
  (declare (type monitor m)
           (type (integer 0 127) sig))
  (when core-dumped-p
    (diag "the monitored command dumped core"))
  (when (and (not (monitor-timed-out-p m)) (%disable-core-dumps))
    (%die-by-signal m sig))
  (when (and (monitor-timed-out-p m) (= sig sb-posix:sigkill))
    (setf (monitor-preserve-status-p m) t))
  (+ 128 sig))

(declaim (inline %command-status))
(defun %command-status (m wstat)
  "Exit status for the wait status WSTAT of the command."
  (declare (type monitor m)
           (type (unsigned-byte 32) wstat))
  (let ((low7 (logand wstat #x7f)))
    (cond ((zerop low7) (ldb (byte 8 8) wstat))
          ((< low7 #x7f) (%signaled-status m low7 (logtest wstat #x80)))
          (t (diag "unknown status from command (~d)" wstat)
             1))))

(defun %supervise (m)
  "In the parent: time the command, wait for it and return the exit status."
  (declare (type monitor m))
  ;; The duration and wait status are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (result wstat err) (%wait-for-child m)
    (if (< result 0)
        (progn
          (diag-errno err "error waiting for command")
          +exit-canceled+)
        (let ((status (%command-status m wstat)))
          (if (and (monitor-timed-out-p m) (not (monitor-preserve-status-p m)))
              +exit-timedout+
              status)))))

(defun run-timeout (duration kill-after term-signal foreground-p
                    preserve-status-p verbose-p argv-list)
  "Supervise ARGV-LIST with DURATION timeout. Returns exit status."
  ;; The arguments are boxed into the monitor.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless foreground-p
    ;; Fails harmlessly when we already lead a session.
    (handler-case (sb-posix:setpgid 0 0)
      (sb-posix:syscall-error ())))
  (let ((m (%make-monitor :command (first argv-list)
                          :term-signal term-signal
                          :kill-after kill-after
                          :foreground-p (and foreground-p t)
                          :preserve-status-p (and preserve-status-p t)
                          :verbose-p (and verbose-p t))))
    (%prepare-signals m)
    (with-c-argv (c-argv argv-list)
      (let ((parent-pid (sb-posix:getpid)))
        (multiple-value-bind (pid fork-errno) (%fork)
          (case pid
            (-1 (diag-errno fork-errno "fork system call failed")
                +exit-canceled+)
            (0 (%run-child m parent-pid c-argv))
            (t (setf (monitor-pid m) pid)
               (unwind-protect
                    (progn (%arm-timer m duration t)
                           (%supervise m))
                 (%delete-timers m)))))))))

;;; api.cl ends here
