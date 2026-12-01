;;; api.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Pure helpers, plus a small strftime-like formatter (SBCL only ships
;;; ISO 8601). Time format selection mirrors who.c's hard_locale check.

;;; Code:

(in-package :who.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Locale detection


(defun hard-locale-time-p ()
  "Return true if LC_TIME is a locale other than C and POSIX, as gnulib's
hard_locale says; C.UTF-8 is one."
  ;; The locale name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((before (%setlocale +lc-all+ nil))
        (name nil))
    (unwind-protect
         (progn
           ;; A name that is not a locale leaves C in force.
           (%setlocale +lc-all+ "C")
           (%setlocale +lc-all+ "")
           (setf name (%setlocale +lc-time+ nil)))
      (when before
        (%setlocale +lc-all+ before)))
    (not (or (null name)
             (string= name "")
             (string= name "C")
             (string= name "POSIX")))))


;;; Time formatting — narrow subset of strftime

(defparameter +month-names+
  #("" "January" "February" "March" "April" "May" "June"
    "July" "August" "September" "October" "November" "December"))

(defparameter +month-abbrevs+
  #("" "Jan" "Feb" "Mar" "Apr" "May" "Jun"
    "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defparameter +day-names+
  #("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(defparameter +day-abbrevs+
  #("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))

(defun %leap-year-p (year)
  (declare (type integer year))
  (and (zerop (mod year 4))
       (or (not (zerop (mod year 100)))
           (zerop (mod year 400)))))

(defparameter +month-days+
  #(0 0 31 59 90 120 151 181 212 243 273 304 334))

(defun format-time-string (unix-seconds format-string)
  "Format UNIX-SECONDS according to FORMAT-STRING (subset of strftime).
   Supports %Y %m %d %e %H %M %S %b %B %a %A %j %%."
  (declare (type integer unix-seconds))
  ;; Calendar fields are from DECODE-UNIVERSAL-TIME and formatted generically.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (format-string)
    (multiple-value-bind (sec min hour date month year dow)
        (decode-universal-time (+ unix-seconds +unix-to-universal+))
      (declare (ignorable sec))
      (with-output-to-string (out)
        (loop with i = 0
              with n = (length format-string)
              ;; DECODE-UNIVERSAL-TIME counts days from Monday.
              with day = (mod (1+ dow) 7)
              while (< i n)
              for c = (char format-string i)
              do (cond
                   ((char= c #\%)
                    (incf i)
                    (when (>= i n) (write-char #\% out) (return))
                    (case (char format-string i)
                      (#\Y (format out "~4,'0d" year))
                      (#\m (format out "~2,'0d" month))
                      (#\d (format out "~2,'0d" date))
                      (#\e (format out "~2d" date))
                      (#\H (format out "~2,'0d" hour))
                      (#\M (format out "~2,'0d" min))
                      (#\S (format out "~2,'0d" sec))
                      (#\b (write-string (aref +month-abbrevs+ month) out))
                      (#\B (write-string (aref +month-names+ month) out))
                      (#\a (write-string (aref +day-abbrevs+ day) out))
                      (#\A (write-string (aref +day-names+ day) out))
                      (#\j (let ((yday (+ (aref +month-days+ month)
                                          date
                                          (if (and (> month 2)
                                                   (%leap-year-p year))
                                              1
                                              0))))
                             (format out "~3,'0d" yday)))
                      (#\% (write-char #\% out))
                      (otherwise
                       (write-char #\% out)
                       (write-char (char format-string i) out))))
                   (t
                    (write-char c out)))
              do (incf i))))))

(defparameter *idle-now* nil
  "Cached `now' for idle_string. Matches who.c's static `now'.
`who:who' dynamically binds this to NIL around each call for library reuse.")

(defun idle-string (when boottime)
  "Return a 5-char idle indicator:
      \"  .  \" — less than a minute
      \"HH:MM\" — HH hours MM minutes
      \" old \" — when > 24 h, or WHEN is not in (BOOTTIME, now].
Uses `*idle-now*' when already bound, or initializes it once from current time;
`who:who' resets `*idle-now*' per invocation via dynamic binding."
  (declare (type integer when boottime))
  ;; Times are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless *idle-now*
    (setf *idle-now* (- (get-universal-time) +unix-to-universal+)))
  (let ((now *idle-now*))
    (if (and (< boottime when)
             (<= when now)
             (< (- now when) (* 24 60 60)))
        (let ((secs (- now when)))
          (if (< secs 60)
              "  .  "
              (format nil "~2,'0d:~2,'0d"
                      (floor secs 3600)
                      (floor (mod secs 3600) 60))))
        " old ")))

;; who.c's time_string
(declaim (inline time-string))
(defun time-string (entry time-format)
  "Format ENTRY's ut_tv.tv_sec using TIME-FORMAT."
  (format-time-string (utmp-entry-ut-tv-sec entry) time-format))

(declaim (inline is-tty-writable-p))
(defun is-tty-writable-p (st-mode)
  (declare (type (unsigned-byte 32) st-mode))
  "Return T iff the tty device's mode grants group write (S_IWGRP).
   GNU's additional TTY_GROUP_NAME check isn't applied on Linux builds."
  (plusp (logand st-mode #o020)))

;;; api.cl ends here
