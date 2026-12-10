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

(defvar *boottime* most-negative-fixnum
  "The latest BOOT_TIME record seen so far by SCAN-ENTRIES.")

(defstruct (who-config (:copier nil))
  (do-lookup       nil :type boolean)
  (short-list      nil :type boolean)
  (short-output    nil :type boolean)
  (include-idle    nil :type boolean)
  (include-heading nil :type boolean)
  (include-mesg    nil :type boolean)
  (include-exit    nil :type boolean)
  (need-boottime   nil :type boolean)
  (need-deadprocs  nil :type boolean)
  (need-login      nil :type boolean)
  (need-initspawn  nil :type boolean)
  (need-clockchange nil :type boolean)
  (need-runlevel   nil :type boolean)
  (need-users      nil :type boolean)
  (my-line-only    nil :type boolean)
  (time-format     "%b %e %H:%M" :type string)
  (time-format-width 12 :type fixnum))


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

(defun format-time-string (unix-seconds format-string)
  "Format UNIX-SECONDS as strftime does with FORMAT-STRING."
  (declare (type (signed-byte 64) unix-seconds)
           (type string format-string))
  (format-local-time unix-seconds format-string))

;; who.c's time_string
(defun time-string (entry time-format)
  "Format the time of ENTRY's record as strftime does with TIME-FORMAT."
  (format-time-string (utmp-entry-ut-tv-sec entry) time-format))

(declaim (inline is-tty-writable-p))
(defun is-tty-writable-p (st-mode)
  (declare (type (unsigned-byte 32) st-mode))
  "Return T iff the tty device's mode grants group write (S_IWGRP).
   GNU's additional TTY_GROUP_NAME check isn't applied on Linux builds."
  (plusp (logand st-mode #o020)))

;;; api.cl ends here
