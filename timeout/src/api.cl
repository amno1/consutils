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

;;; Signal translation (operand2sig / sig2str), timer setup, and
;;; fork/sigwaitinfo/waitpid process supervision for timeout.

;;; Code:

(in-package :timeout.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +uint-max+ #xffffffff)

(deftype byte-buffer () '(simple-array (unsigned-byte 8) (*)))

(declaim (inline %byte-buffer))
(defun %byte-buffer (size)
  (declare (type (integer 0 4096) size))
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *sbcl-sigs* '(4 5 7 8 11 12)
  "ILL, TRAP, BUS, FPE, SEGV and USR2, whose handlers SBCL itself relies on.")

(defparameter *term-sigs*
  '(14 2 3 1 15 13 10 6 24 25 31 26 27 29 30 16))

(defun operand-to-sig (operand)
  "Return the signal number from 0 to 64 that OPERAND means.  If it means none,
print a diagnostic and return NIL."
  ;; The signal number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (signal-number operand)
      (progn
        (diag "~a: invalid signal" (quote-arg operand))
        nil)))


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
  "Ask for a SIGALRM after DURATION seconds.  Return true if we made a timer
for it.  TIMERID-BUF then holds the timer."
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
  "Unblock SIG and return what sigprocmask returns.  SET-BUF is used as
scratch space."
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
  (fill sa-buf 0)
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
  "Put every signal that the monitor has to wait for into M's wait set."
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
          (when (and (not (member s *sbcl-sigs*))
                     (%sig-needs-handling-p s term sa-buf))
            (%sigaddset set s)))
        (when (<= 1 rtmin rtmax)
          (loop for s from rtmin to rtmax
                when (%sig-needs-handling-p s term sa-buf)
                  do (%sigaddset set s)))
        (when (plusp term)
          (%sigaddset set term))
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

(defun %restore-signal-mask (set-buf)
  "Restore the process signal mask to SET-BUF."
  (declare (type byte-buffer set-buf))
  (sb-sys:with-pinned-objects (set-buf)
    (%sigprocmask +sig-setmask+ (sb-sys:vector-sap set-buf)
                  (sb-sys:int-sap 0))))

(defun %restore-ignored-signals ()
  "SBCL puts handlers of its own in place when it starts.  Ignore again those
signals that were inherited as ignored, which GNU timeout leaves alone."
  (dolist (sig *term-sigs*)
    (declare (type fixnum sig))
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
  "Fork.  Return the pid and 0, or -1 and the errno."
  (handler-case (values (fork-single-threaded) 0)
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
      (when (and (not (member s *sbcl-sigs*))
                 (> (%get-sig-handler s (monitor-sa-buf m)) 1))
        (%default-signal s)))
    (when (and (plusp term) (not (member term *sbcl-sigs*)))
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
  "Make the monitor get SIGALRM after DURATION seconds."
  (declare (type monitor m)
           (type double-float duration)
           ;; The timer id is a raw pointer, boxed in the list.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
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
  "Pass SIG, which the monitor received, on to the command."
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
      (%delete-timers m)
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
  "Call waitpid without blocking.  Return its result, the status and the
errno."
  (declare (type fixnum pid))
  (handler-case (multiple-value-bind (result status)
                    (sb-posix:waitpid pid sb-posix:wnohang)
                  (values result status 0))
    (sb-posix:syscall-error (e)
      (values -1 0 (sb-posix:syscall-errno e)))))

(defun %wait-for-child (m)
  "Handle signals until the command ends, then return the values of
%POLL-CHILD."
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
  "Return the exit status for a command that SIG killed."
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
  "Return the exit status that matches WSTAT, the command's wait status."
  (declare (type monitor m)
           (type (unsigned-byte 32) wstat))
  (let ((low7 (logand wstat #x7f)))
    (cond ((zerop low7) (ldb (byte 8 8) wstat))
          ((< low7 #x7f) (%signaled-status m low7 (logtest wstat #x80)))
          (t (diag "unknown status from command (~d)" wstat)
             1))))

(defun %supervise (m)
  "Run in the parent.  Time the command, wait for it and return the exit
status."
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
  "Run the command in ARGV-LIST with a timeout of DURATION seconds, and return
its exit status."
  ;; The arguments are boxed into the monitor.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless (and argv-list (stringp (first argv-list)))
    (diag "missing command")
    (return-from run-timeout +exit-canceled+))
  (unless foreground-p
    ;; Fails harmlessly when we already lead a session.
    (handler-case (sb-posix:setpgid 0 0)
      (sb-posix:syscall-error ())))
  (let ((m (%make-monitor :command (first argv-list)
                          :term-signal term-signal
                          :kill-after kill-after
                          :foreground-p (and foreground-p t)
                          :preserve-status-p (and preserve-status-p t)
                          :verbose-p (and verbose-p t)))
        (caller-set (%byte-buffer +sizeof-sigset+)))
    (sb-sys:with-pinned-objects (caller-set)
      (%sigprocmask +sig-setmask+ (sb-sys:int-sap 0)
                    (sb-sys:vector-sap caller-set)))
    (unwind-protect
         (progn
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
                           (progn
                             (when (plusp duration)
                               (%arm-timer m duration t))
                             (%supervise m))
                        (%delete-timers m))))))))
      (%restore-signal-mask caller-set))))


;;; Host-safe supervision via spawn-process + pidfd/poll

(defconstant +pollin+ 1)

(declaim (inline %monotonic-ns))
(defun %monotonic-ns ()
  "Return the current time of SBCL's internal real time clock in nanoseconds."
  ;; Integer arithmetic can exceed fixnum bounds on 32-bit or long runs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (values (truncate (* (get-internal-real-time) 1000000000)
                    internal-time-units-per-second)))

(defun %duration-to-ns (seconds)
  "Return SECONDS in nanoseconds, or NIL when it is 1e9 seconds or more."
  (declare (type double-float seconds))
  (cond ((<= seconds 0.0d0) 0)
        ((>= seconds 1.0d9) nil)
        (t (max 1 (the (integer 0 *) (truncate (* seconds 1.0d9)))))))

(defun %send-pid-signal (pid pidfd sig)
  "Send SIG to PID via PIDFD when available, falling back to kill(2)."
  (declare (type fixnum pid pidfd sig)
           ;; The null SAP is boxed at the full call.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless (and (>= pidfd 0)
               (zerop (the fixnum
                           (%pidfd-send-signal pidfd sig
                                               (sb-sys:int-sap 0) 0))))
    (handler-case (sb-posix:kill pid sig)
      (sb-posix:syscall-error ()))))

(defun %send-timeout-signals (pid pidfd sig foreground cmd-name verbose)
  "Deliver SIG (and SIGCONT when needed) to PID and its process group."
  ;; cmd-name can be a string or octet vector.
  (declare (type fixnum pid pidfd sig)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when verbose
    (diag "sending signal ~a to command ~a"
          (sig-to-str sig)
          (quote-arg cmd-name)))
  (%send-pid-signal pid pidfd sig)
  (unless foreground
    (handler-case (sb-posix:kill (- pid) sig)
      (sb-posix:syscall-error ()))
    (unless (or (= sig sb-posix:sigkill) (= sig sb-posix:sigcont))
      (%send-pid-signal pid pidfd sb-posix:sigcont)
      (handler-case (sb-posix:kill (- pid) sb-posix:sigcont)
        (sb-posix:syscall-error ())))))

(defun %poll-wait-step (pidfd deadline-ns pollfd-buf req-buf rem-buf)
  "Wait once, until PIDFD becomes readable, DEADLINE-NS passes or a short sleep
ends.  Return :EXPIRED if the deadline had already passed, and NIL otherwise."
  ;; Mixed integer nanoseconds vs SAP polling buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((remaining-ns (when deadline-ns (- deadline-ns (%monotonic-ns)))))
    (when (and remaining-ns (<= remaining-ns 0))
      (return-from %poll-wait-step :expired))
    (cond
      ((>= pidfd 0)
       (let ((timeout-ms (if remaining-ns
                             (min 1000000 (ceiling remaining-ns 1000000))
                             -1)))
         (sb-sys:with-pinned-objects (pollfd-buf)
           (let ((sap (sb-sys:vector-sap pollfd-buf)))
             (setf (sb-sys:signed-sap-ref-32 sap 0) pidfd
                   (sb-sys:signed-sap-ref-16 sap 4) +pollin+
                   (sb-sys:signed-sap-ref-16 sap 6) 0)
             (%poll sap 1 timeout-ms))))
       nil)
      (t
       (let ((slice-ns (if remaining-ns (min 5000000 remaining-ns) 5000000)))
         (sb-sys:with-pinned-objects (req-buf rem-buf)
           (let ((rsap (sb-sys:vector-sap req-buf)))
             (multiple-value-bind (sec nsec) (truncate slice-ns 1000000000)
               (setf (sb-sys:signed-sap-ref-64 rsap 0) sec
                     (sb-sys:signed-sap-ref-64 rsap 8) nsec)
               (%nanosleep rsap (sb-sys:vector-sap rem-buf))))))
       nil))))

(defun %decode-spawn-timeout-status (wstat timed-out-p preserve-status)
  "Return the exit code for a spawned command whose waitpid status is WSTAT."
  (declare (type (unsigned-byte 32) wstat))
  (let ((low7 (logand wstat #x7f)))
    (cond ((zerop low7)
           (let ((code (ldb (byte 8 8) wstat)))
             (if (and timed-out-p (not preserve-status))
                 +exit-timedout+
                 code)))
          ((< low7 #x7f)
           (when (logtest wstat #x80)
             (diag "the monitored command dumped core"))
           (let ((preserve (or preserve-status
                               (and timed-out-p (= low7 sb-posix:sigkill)))))
             (if (and timed-out-p (not preserve))
                 +exit-timedout+
                 (+ 128 low7))))
          (t
           (diag "unknown status from command (~d)" wstat)
           (if (and timed-out-p (not preserve-status)) +exit-timedout+ 1)))))

(defun %timeout-argument-error (cmd-list duration kill-after signal)
  "Return what is wrong with the arguments of SPAWN-TIMEOUT, or NIL."
  ;; Public API: accepts numeric and list values.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((not (and cmd-list
               (typep (first cmd-list)
                      '(or string (vector (unsigned-byte 8))))))
     "missing command")
    ((not (and (realp duration) (>= duration 0))) "invalid time interval")
    ((not (and (realp kill-after) (>= kill-after 0)))
     "invalid kill-after interval")
    ((not (and (integerp signal) (<= 0 signal 64))) "invalid signal")))

(defun %report-spawn-failure (stage serr cmd-name)
  "Report that CMD-NAME did not start, and return what SPAWN-TIMEOUT returns
for that.  STAGE and SERR say where the spawn failed, and with which errno."
  (cond
    ((eq stage :execve)
     (diag-errno serr "failed to run command ~a" (quote-arg cmd-name))
     (values (if (eql serr sb-posix:enoent)
                 +exit-enoent+
                 +exit-cannot-invoke+)
             nil serr))
    (t
     (diag-errno serr "cannot run command ~a" (quote-arg cmd-name))
     (values +exit-canceled+ nil serr))))

(defstruct (watch (:copier nil))
  "What SPAWN-TIMEOUT knows about its child while it waits for it."
  (pid 0 :type fixnum)
  (pidfd -1 :type fixnum)
  (signal 15 :type fixnum)
  foreground
  preserve-status
  verbose
  cmd-name
  kill-after-p
  kill-after-ns
  deadline-ns
  (phase :done-signaling)
  timed-out-p
  reaped-p
  (pollfd-buf (%byte-buffer 8))
  (req-buf (%byte-buffer 16))
  (rem-buf (%byte-buffer 16)))

(defun %watch-signal (watch sig)
  "Send SIG to the child that WATCH is waiting for."
  (%send-timeout-signals (watch-pid watch) (watch-pidfd watch) sig
                         (watch-foreground watch) (watch-cmd-name watch)
                         (watch-verbose watch)))

(defun %watch-first-signal (watch)
  "The duration has run out.  Send the signal and set up the wait for the
KILL signal, if one was asked for."
  ;; Nanoseconds may be bignums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (watch-timed-out-p watch) t)
  (%watch-signal watch (watch-signal watch))
  (let ((ka-ns (watch-kill-after-ns watch)))
    (setf (watch-phase watch)
          (if (watch-kill-after-p watch) :waiting-kill :done-signaling)
          (watch-deadline-ns watch)
          (when ka-ns (+ (%monotonic-ns) ka-ns)))))

(defun %watch-expired (watch)
  "Act on the deadline of WATCH having passed."
  (ecase (watch-phase watch)
    (:waiting-deadline (%watch-first-signal watch))
    (:waiting-kill
     (%watch-signal watch sb-posix:sigkill)
     (setf (watch-phase watch) :done-signaling
           (watch-deadline-ns watch) nil))
    (:done-signaling
     (setf (watch-deadline-ns watch) nil))))

(defun %watch-step (watch)
  "Look at the child once, and wait a while if it is still running.  Return the
values of SPAWN-TIMEOUT when the wait is over, and NIL until then."
  (multiple-value-bind (res wstat werr) (%poll-child (watch-pid watch))
    (declare (type fixnum res werr)
             (type (unsigned-byte 32) wstat))
    (cond
      ((> res 0)
       (setf (watch-reaped-p watch) t)
       (values (%decode-spawn-timeout-status wstat
                                             (watch-timed-out-p watch)
                                             (watch-preserve-status watch))
               (watch-timed-out-p watch)
               0))
      ((< res 0)
       (unless (= werr sb-posix:eintr)
         (setf (watch-reaped-p watch) t)
         (diag-errno werr "error waiting for command")
         (values +exit-canceled+ (watch-timed-out-p watch) werr)))
      ((eq (%poll-wait-step (watch-pidfd watch) (watch-deadline-ns watch)
                            (watch-pollfd-buf watch) (watch-req-buf watch)
                            (watch-rem-buf watch))
           :expired)
       (%watch-expired watch)
       nil))))

(defun %kill-child (pid foreground)
  "Kill the child PID and reap it.  Its process group is killed too, unless it
runs in the FOREGROUND."
  (unless foreground
    (handler-case (sb-posix:kill (- pid) sb-posix:sigkill)
      (sb-posix:syscall-error ())))
  (handler-case (sb-posix:kill pid sb-posix:sigkill)
    (sb-posix:syscall-error ()))
  (wait-process pid :error-on-echild nil))

(defun %watch-child (watch)
  "Wait for the child of WATCH, and return the values of SPAWN-TIMEOUT."
  (unwind-protect
       (loop (multiple-value-bind (status timed-out-p errno)
                 (%watch-step watch)
               (when status
                 (return (values status timed-out-p errno)))))
    (when (>= (watch-pidfd watch) 0)
      (%close (watch-pidfd watch)))
    (unless (watch-reaped-p watch)
      (%kill-child (watch-pid watch) (watch-foreground watch)))))

(defun %start-watch (watch duration kill-after)
  "Set the deadline and the first phase of WATCH.  DURATION and KILL-AFTER are
in seconds."
  ;; Seconds may be any real.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dur (float duration 0.0d0))
        (ka (float kill-after 0.0d0)))
    (setf (watch-kill-after-p watch) (plusp ka)
          (watch-kill-after-ns watch) (when (plusp ka) (%duration-to-ns ka)))
    (when (plusp dur)
      (setf (watch-phase watch) :waiting-deadline)
      (let ((dur-ns (%duration-to-ns dur)))
        (when dur-ns
          (setf (watch-deadline-ns watch) (+ (%monotonic-ns) dur-ns)))))
    watch))

(defun spawn-timeout (duration command
                      &key (kill-after 0.0d0) (signal 15)
                           foreground preserve-status verbose
                           (environment nil env-supplied-p))
  "Spawn COMMAND in isolation with DURATION timeout without mutating host
process group or global signal handlers/masks.

Returns (VALUES EXIT-STATUS TIMED-OUT-P ERRNO)."
  ;; Public API: accepts numeric/list values and returns boxed integer status.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((cmd-list (if (listp command) command (list command)))
         (problem (%timeout-argument-error cmd-list duration
                                           kill-after signal)))
    (when problem
      (diag problem)
      (return-from spawn-timeout (values +exit-canceled+ nil 0)))
    (multiple-value-bind (pid stage serr)
        (apply #'spawn-process cmd-list
               :flags (if foreground
                          +spawn-reset-signals+
                          (logior +spawn-reset-signals+ +spawn-setpgid+))
               :wait nil
               (when env-supplied-p (list :environment environment)))
      (if pid
          (%watch-child
           (%start-watch (make-watch :pid pid :pidfd (%pidfd-open pid 0)
                                     :signal signal :foreground foreground
                                     :preserve-status preserve-status
                                     :verbose verbose
                                     :cmd-name (first cmd-list))
                         duration kill-after))
          (%report-spawn-failure stage serr (first cmd-list))))))

;;; api.cl ends here
