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
  (when debug
    (diag "output format: ~a" (quote-arg format)))
  (let* ((text (or (format-date format sec nsec tzstring use-c-locale) ""))
         (werr (write-all out-fd (system-octets (format nil "~a~%" text)))))
    (when werr
      (diag-errno werr "write error")
      (sb-ext:exit :code 1 :abort t))
    t))

(defun %batch-convert (filename format use-c-locale tzstring debug)
  (with-cstrings (filename)
    (let ((in-stdin (string= filename "-"))
          (ok t))
      (let ((stream (if in-stdin
                        *standard-input*
                        (handler-case
                            (open filename
                                  :direction :input
                                  :external-format (name-external-format))
                          (error ()
                            (diag-errno sb-posix:enoent "~a"
                                        (quotef-arg filename))
                            (sb-ext:exit :code 1 :abort t))))))
        (unwind-protect
             (loop for line = (read-line stream nil nil)
                   while line
                   do (multiple-value-bind (sec nsec valid)
                          (parse-datetime line tzstring)
                        (if valid
                            (%show-date-line format use-c-locale sec nsec
                                             tzstring debug)
                            (progn
                              (diag "invalid date ~a" (quote-arg line))
                              (setf ok nil)))))
          (unless in-stdin
            (ignore-errors (close stream)))))
      ok)))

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
                                 debug))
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
             (multiple-value-bind (s ns) (current-time)
               (setf sec s nsec ns))))
          (when set-p
            (let ((err (set-system-time sec nsec)))
              (when err
                (diag-errno err "cannot set date")
                (setf ok nil))))
          (%show-date-line format use-c sec nsec tz debug out-fd)))
    (if ok 0 1)))
;;; driver.cl ends here
