;;; driver.cl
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

;;; Execution driver for date: resolves the timestamp (now, -d, -f, -r,
;;; --resolution, -s, or POSIX operand), sets the clock if requested, and
;;; prints formatted output.

;;; Code:

(in-package #:date.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %show-date-line
    (format use-c-locale sec nsec tzstring debug &optional (out-fd 1))
  "Print the time (SEC, NSEC) as FORMAT says; return NIL if formatting fails."
  (when debug
    (diag "output format: ~a" (quote-arg format)))
  (let ((text (format-date format sec nsec tzstring use-c-locale)))
    (unless text
      (diag "time ~d is out of range" sec)
      (return-from %show-date-line nil))
    (out-octets (system-octets text))
    (out-byte 10)
    (let ((werr (flush-output-buffer out-fd)))
      (when werr
        (diag-errno werr "write error")
        (maybe-exit 1)))
    t))

(defun %open-date-file (filename)
  "Return a stream of the lines of FILENAME, or diagnose and return NIL."
  (declare (type string filename))
  ;; The descriptor and the errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (let ((fd (sb-posix:open filename sb-posix:o-rdonly))
            (stream nil))
        (unwind-protect
             (cond ((mode-type-p (fd-mode fd) +s-ifdir+)
                    (diag-errno sb-posix:eisdir "~a: read error"
                                (quotef-arg filename))
                    nil)
                   (t
                    (setf stream
                          (sb-sys:make-fd-stream
                           fd :input t :auto-close nil
                              :external-format (name-external-format)))
                    stream))
          (unless stream
            (ignore-errors (sb-posix:close fd)))))
    (sb-posix:syscall-error (e)
      (diag-errno (sb-posix:syscall-errno e) "~a" (quotef-arg filename))
      nil)))

(defun %convert-lines
    (stream format use-c-locale tzstring debug &optional (out-fd 1))
  "Print the date each line of STREAM describes; return false if one failed."
  (loop with ok = t
        for line = (read-line stream nil nil)
        while line
        do (multiple-value-bind (sec nsec valid)
               (parse-datetime line tzstring)
             (cond ((not valid)
                    (diag "invalid date ~a" (quote-arg line))
                    (setf ok nil))
                   ((not (%show-date-line format use-c-locale sec nsec
                                          tzstring debug out-fd))
                    (setf ok nil))))
        finally (return ok)))

(defun %batch-convert
    (filename format use-c-locale tzstring debug &optional (out-fd 1))
  "Convert the lines of the file FILENAME, or standard input if \"-\"; return
true if all of it could be done."
  (with-cstrings (filename)
    (with-tz tzstring
      (if (string= filename "-")
          (%convert-lines *standard-input* format use-c-locale tzstring debug
                          out-fd)
          (let ((stream (%open-date-file filename)))
            (and stream
                 (unwind-protect
                      (%convert-lines stream format use-c-locale tzstring debug
                                      out-fd)
                   (sb-posix:close (sb-sys:fd-stream-fd stream)))))))))

(defun %config-format (config)
  "Return the format to print the time with, as CONFIG asks."
  (adjust-resolution (or (date-config-format config)
                         (if (date-config-get-resolution config)
                             "%s.%N"
                             (default-date-format)))))

(defun %reference-time (filename)
  "Return the time FILENAME was modified, as seconds and nanoseconds, or
diagnose and return NIL."
  (multiple-value-bind (sec nsec err) (file-mtime filename)
    (cond (err (diag-errno err "~a" (quotef-arg filename))
               nil)
          (t (values sec nsec)))))

(defun %posix-time (operand tz)
  "Return the time the POSIX operand OPERAND gives in the zone TZ, or diagnose
and return NIL."
  (multiple-value-bind (sec nsec valid) (parse-posix-time operand tz)
    (cond (valid (values sec nsec))
          (t (diag "invalid date ~a" (quote-arg operand))
             nil))))

(defun %datestr-time (datestr tz)
  "Return the time DATESTR describes in the zone TZ, or diagnose and return
NIL."
  (multiple-value-bind (sec nsec valid) (parse-datetime datestr tz)
    (cond (valid (values sec nsec))
          (t (diag "invalid date ~a" (quote-arg datestr))
             nil))))

(defun %time-now ()
  "Return the current time, or diagnose and return NIL."
  (multiple-value-bind (sec nsec-or-err) (current-time)
    (cond (sec (values sec nsec-or-err))
          (t (diag-errno nsec-or-err "cannot get current time")
             nil))))

(defun %requested-time (config tz)
  "Return the seconds and nanoseconds of the time CONFIG asks for, in the zone
TZ.  Return NIL, after a diagnostic, if it cannot be had."
  (let ((datestr (or (date-config-set-datestr config)
                     (date-config-datestr config))))
    (cond
      ((date-config-reference config)
       (%reference-time (date-config-reference config)))
      ((date-config-get-resolution config) (time-resolution))
      ((date-config-posix-operand config)
       (%posix-time (date-config-posix-operand config) tz))
      (datestr (%datestr-time datestr tz))
      (t (%time-now)))))

(defun %set-clock (sec nsec)
  "Set the system clock to SEC and NSEC; return true if that worked."
  (let ((err (set-system-time sec nsec)))
    (when err
      (diag-errno err "cannot set date"))
    (not err)))

(defun %convert-time (config format use-c tz out-fd)
  "Print the one time CONFIG asks for, and set the clock to it first if asked
to.  Return true if all of that worked."
  (multiple-value-bind (sec nsec) (%requested-time config tz)
    (when sec
      ;; A POSIX operand sets the clock, as -s does.
      (let* ((set-p (or (date-config-set-date config)
                        (and (date-config-posix-operand config)
                             (not (date-config-reference config))
                             (not (date-config-get-resolution config)))))
             (was-set (or (not set-p) (%set-clock sec nsec)))
             (shown (%show-date-line format use-c sec nsec tz
                                     (date-config-debug config) out-fd)))
        (and was-set shown)))))

(defun run (config &key (out-fd 1))
  "Execute date according to CONFIG; returns exit status."
  (let ((format (%config-format config))
        (use-c (date-config-format-in-c-locale config))
        (tz (or (date-config-tzstring config) (sb-ext:posix-getenv "TZ")))
        (file (date-config-batch-file config)))
    (if (if file
            (%batch-convert file format use-c tz (date-config-debug config)
                            out-fd)
            (%convert-time config format use-c tz out-fd))
        0
        1)))
;;; driver.cl ends here
