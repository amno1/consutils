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

;;; Niceness parsing and get/adjust operations via getpriority(2) and
;;; setpriority(2).

;;; Code:

(in-package :nice.api)

(declaim (ftype (function (string)
                          (values (or null (integer #.+min-adjustment+
                                                    #.+max-adjustment+))
                                  &optional))
                parse-adjustment))

(defun parse-adjustment (str)
  "Return STR as a niceness adjustment, clamped to the range that an adjustment
can have.  Return NIL if STR is not a base 10 integer."
  (with-cstrings (str)
    (let* ((len (length str))
           (start (or (position-if-not
                       (lambda (c) (whitespace-char-p c :ascii))
                       str)
                      len))
           (signed (and (< start len) (find (char str start) "+-")))
           (digits (if signed (1+ start) start)))
      (when (and (< digits len)
                 (not (position-if-not
                       (lambda (c) (decimal-digit-char-p c :ascii))
                       str :start digits)))
        (let* ((first (or (position #\0 str :start digits :test #'char/=)
                          len))
               ;; Past two digits the number need not be read to be clamped.
               (magnitude
                 (cond ((= first len) 0)
                       ((> (- len first) 2) +max-adjustment+)
                       (t (min +max-adjustment+
                               (parse-integer str :start first))))))
          (if (eql signed #\-) (- magnitude) magnitude))))))

(declaim (ftype (function () (values (or null (signed-byte 32))
                                     (or null errno) &optional))
                get-niceness)
         (ftype (function (integer) (values (or null errno) boolean &optional))
                adjust-niceness))

(defun get-niceness ()
  "Return (values niceness nil) on success, or (values nil errno) on error."
  (clear-errno)
  (let ((n (%getpriority +prio-process+ 0))
        (err (errno)))
    (if (and (= n -1) (not (zerop err)))
        (values nil err)
        (values n nil))))

(defun adjust-niceness (inc)
  "Add INC to the niceness of this process, after clamping INC to the range of
an adjustment.

Return NIL, or the errno if that failed.  The second value is true when it was
reading the niceness that failed."
  (multiple-value-bind (cur err) (get-niceness)
    (if err
        (values err t)
        (let ((change (max +min-adjustment+ (min inc +max-adjustment+))))
          (clear-errno)
          (values (if (= (%setpriority +prio-process+ 0 (+ cur change)) -1)
                      (errno)
                      nil)
                  nil)))))

(defun %adjustment-value (adjustment)
  "Return ADJUSTMENT as an integer.  If it is not one, print a diagnostic and
return NIL."
  (cond
    ((integerp adjustment) adjustment)
    ((and (stringp adjustment) (parse-adjustment adjustment)))
    (t
     (diag "invalid adjustment ~a"
           (quote-arg (if (stringp adjustment)
                          adjustment
                          (princ-to-string adjustment))))
     nil)))

(defun %target-niceness (current increment)
  "Return the niceness to ask for when INCREMENT is added to CURRENT."
  (let ((change (max +min-adjustment+ (min increment +max-adjustment+))))
    (max (- +nzero+) (min (+ current change) (1- +nzero+)))))

(defun %report-spawn-failure (stage serr name)
  "Report that the command NAME did not start, and return the exit code for
that.  STAGE and SERR say where the spawn failed, and with which errno."
  (cond
    ((eq stage :execve)
     (diag-errno serr "~a" (quote-arg name))
     (return-from %report-spawn-failure
       (if (eql serr sb-posix:enoent) +exit-enoent+ +exit-cannot-invoke+)))
    ((eq stage :setpriority)
     (diag-errno serr "cannot set niceness"))
    ((and (eq stage :fork)
          (or (eql serr sb-posix:eagain)
              (eql serr sb-posix:enomem)))
     (diag-errno serr "cannot fork for ~a" (quote-arg name)))
    (t
     (diag-errno serr "cannot spawn ~a" (quote-arg name))))
  +exit-canceled+)

(defun %wait-for-command (pid name warnings)
  "Wait for the child PID that runs NAME, and return what SPAWN-NICE returns
when it is asked to wait."
  (multiple-value-bind (status sig werr) (wait-process pid)
    (let ((exit (or status (and sig (+ 128 sig)))))
      (cond
        ((and exit (null werr)) (values exit 0 nil warnings))
        (t
         (if (eq sig :already-reaped)
             (diag "child ~d already reaped" pid)
             (diag-errno werr "cannot wait for ~a" (quote-arg name)))
         (values nil +exit-canceled+ werr warnings))))))

(defun spawn-nice (command &key (adjustment 10) environment
                                (reset-signals t) (wait nil))
  "Spawn COMMAND in a child process with niceness adjusted by ADJUSTMENT,
without mutating the current Lisp process's priority.

COMMAND must be a non-empty list of strings or octet vectors. ENOEXEC always
falls back to /bin/sh identically to execvp(3).
When WAIT is NIL (default), returns (VALUES PID 0 NIL WARNINGS) on spawn
success or (VALUES NIL EXIT-CODE ERRNO WARNINGS) on failure.
When WAIT is T, emits any setpriority warnings immediately before waiting, then
waits for the child and returns (VALUES STATUS 0 NIL WARNINGS) on completion or
\(VALUES NIL EXIT-CODE ERRNO WARNINGS) on failure (using +EXIT-CANCELED+ for
pre-exec/wait failures and +EXIT-ENOENT+/+EXIT-CANNOT-INVOKE+ for execve)."
  (assert (consp command) (command)
          "COMMAND must be a non-empty list of strings or octet vectors, got ~
           ~S"
          command)
  (let ((increment (%adjustment-value adjustment)))
    (unless increment
      (return-from spawn-nice (values nil +exit-canceled+ nil nil)))
    (multiple-value-bind (current err) (get-niceness)
      (when err
        (diag-errno err "cannot get niceness")
        (return-from spawn-nice (values nil +exit-canceled+ err nil)))
      (multiple-value-bind (pid stage serr warnings)
          (spawn-process command
                         :flags (logior +spawn-set-priority+
                                        (if reset-signals
                                            +spawn-reset-signals+
                                            0))
                         :priority (%target-niceness current increment)
                         :environment environment
                         :wait nil)
        (dolist (w warnings)
          (when (eq (car w) :setpriority)
            (diag-errno (cdr w) "cannot set niceness")))
        (cond
          (pid (if wait
                   (%wait-for-command pid (first command) warnings)
                   (values pid 0 nil warnings)))
          (t (values nil
                     (%report-spawn-failure stage serr (first command))
                     serr warnings)))))))

;;; api.cl ends here
