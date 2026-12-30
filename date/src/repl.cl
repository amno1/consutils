;;; repl.cl -- date as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:date.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %date-spec (name specs)
  "Return the format that NAME, a string or symbol, stands for in SPECS."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (cdr (assoc (string name) specs :test #'string-equal))
      (error "date: invalid format name ~s" name)))

(defun %date-resolve-format (format iso-8601 rfc-email rfc-3339 resolution)
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    (format format)
    (rfc-email date.api:*rfc-email-format*)
    (iso-8601 (%date-spec (if (eq iso-8601 t) :date iso-8601)
                          date.api:*iso-specs*))
    (rfc-3339 (%date-spec rfc-3339 date.api:*rfc-3339-specs*))
    (resolution "%s.%N")
    (t (date.api:default-date-format))))

(defun %date-of-lines (file tz emit)
  "Call EMIT with the seconds and nanoseconds of each date line of FILE, where
\"-\" is standard input, read in the time zone TZ.  Return the list of what
EMIT returns."
  (declare (type function emit))
  (let* ((stdin-p (equal file "-"))
         (in (if stdin-p
                 *standard-input*
                 (open file :direction :input :external-format :utf-8))))
    (unwind-protect
         (loop for line = (read-line in nil nil)
               while line
               collect (multiple-value-bind (s ns valid)
                           (date.api:parse-datetime line tz)
                         (unless valid
                           (error "date: invalid date ~s" line))
                         (funcall emit s ns)))
      (unless stdin-p (close in)))))

(defun date:date (&key date file format iso-8601 rfc-email rfc-3339 reference
                       resolution set utc debug tz (stream *standard-output*))
  "Display or set the system date and time.
Supports -d DATE, -f FILE, +FORMAT, -I ISO-8601, -R RFC-EMAIL, --rfc-3339,
-r REFERENCE, --resolution, -s SET, and -u UTC. Returns the formatted string
(or list of strings when FILE is given) and prints to STREAM if non-nil."
  (declare (ignore debug))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((raw-fmt
          (%date-resolve-format format iso-8601 rfc-email rfc-3339 resolution))
         (fmt (date.api:adjust-resolution raw-fmt))
         (use-c (not (null rfc-email)))
         (eff-tz (or tz (when utc "UTC0") (sb-ext:posix-getenv "TZ"))))
    (labels ((emit-ts (sec nsec)
               (let ((txt (or (date.api:format-date fmt sec nsec
                                                    eff-tz use-c)
                              "")))
                 (conslib.lisp:emit-text txt stream t))))
      (cond
        (file
         (%date-of-lines file eff-tz #'emit-ts))
        (reference
         (multiple-value-bind (s ns err) (date.api:file-mtime reference)
           (when err
             (error "date: ~a: ~a" reference (conslib.common:strerror err)))
           (emit-ts s ns)))
        (resolution
         (multiple-value-bind (s ns) (date.api:time-resolution)
           (emit-ts s ns)))
        ((or date set)
         (let ((ds (or set date)))
           (multiple-value-bind (s ns valid)
               (date.api:parse-datetime ds eff-tz)
             (unless valid
               (error "date: invalid date ~s" ds))
             (when set
               (let ((err (date.api:set-system-time s ns)))
                 (when err
                   (error "date: cannot set date: ~a"
                          (conslib.common:strerror err)))))
             (emit-ts s ns))))
        (t
         (multiple-value-bind (s ns) (date.api:current-time)
           (emit-ts s ns)))))))

(defun date:date-string (&rest options)
  "Return what DATE writes, as a string.

OPTIONS are the keyword arguments of DATE other than STREAM."
  (with-output-to-string (out)
    (apply #'date:date :stream out options)))

;;; repl.cl ends here
