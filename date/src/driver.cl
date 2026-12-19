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

(in-package :date)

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

(defun run (config &key (out-fd 1))
  "Execute date according to CONFIG; returns exit status."
  (let* ((raw-fmt (or (date-config-format config)
                      (if (date-config-get-resolution config)
                          "%s.%N"
                          (default-date-format))))
         (format (adjust-resolution raw-fmt))
         (use-c (date-config-format-in-c-locale config))
         (tz (or (date-config-tzstring config) (sb-ext:posix-getenv "TZ")))
         (debug (date-config-debug config))
         (ok t))
    (if (date-config-batch-file config)
        (setf ok (%batch-convert (date-config-batch-file config) format use-c tz
                                 debug out-fd))
        (let ((sec nil) (nsec 0) (set-p (date-config-set-date config)))
          (cond
            ((date-config-reference config)
             (multiple-value-bind (s ns err)
                 (file-mtime (date-config-reference config))
               (when err
                 (diag-errno err "~a"
                             (quotef-arg (date-config-reference config)))
                 (return-from run 1))
               (setf sec s nsec ns)))
            ((date-config-get-resolution config)
             (multiple-value-bind (rs rns) (time-resolution)
               (setf sec rs nsec rns)))
            ((date-config-posix-operand config)
             (setf set-p t)
             (multiple-value-bind (s ns valid)
                 (parse-posix-time (date-config-posix-operand config) tz)
               (unless valid
                 (diag "invalid date ~a"
                       (quote-arg (date-config-posix-operand config)))
                 (return-from run 1))
               (setf sec s nsec ns)))
            ((or (date-config-datestr config) (date-config-set-datestr config))
             (let ((ds (or (date-config-set-datestr config)
                           (date-config-datestr config))))
               (multiple-value-bind (s ns valid) (parse-datetime ds tz)
                 (unless valid
                   (diag "invalid date ~a" (quote-arg ds))
                   (return-from run 1))
                 (setf sec s nsec ns))))
            (t
             (multiple-value-bind (s ns-or-err) (current-time)
               (unless s
                 (diag-errno ns-or-err "cannot get current time")
                 (return-from run 1))
               (setf sec s nsec ns-or-err))))
          (when set-p
            (let ((err (set-system-time sec nsec)))
              (when err
                (diag-errno err "cannot set date")
                (setf ok nil))))
          (unless (%show-date-line format use-c sec nsec tz debug out-fd)
            (setf ok nil))))
    (if ok 0 1)))
;;; driver.cl ends here
