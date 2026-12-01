;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; The driver: WHO-CONFIG struct, SCAN-ENTRIES, LIST-ENTRIES-WHO, WHO.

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


;;; TTY name for -m

(defun %stdin-tty-name ()
  "Return ttyname(STDIN_FILENO) with the /dev/ prefix stripped, or NIL."
  (let ((full (let ((f (%ttyname 0))) (and f (cstr f)))))
    (when full
      (if (and (>= (length full) 5)
               (string= full "/dev/" :end1 5 :end2 5))
          (subseq full 5)
          full))))

(defun %str-endswith-p (s suffix)
  (declare (type string s suffix))
  (with-cstrings (s suffix)
    (and (>= (length s) (length suffix))
         (string= s suffix :start1 (- (length s) (length suffix))))))


;;; scan-entries

;; Mirrors who.c's scan-entries
(defun scan-entries (config entries)
  "Walk ENTRIES in order, printing each matching record per CONFIG."
  (when (who-config-include-heading config)
    (print-heading config))

  (let ((ttyname (when (who-config-my-line-only config)
                   (%stdin-tty-name))))
    ;; If -m was requested but stdin isn't a tty, produce no output.
    (when (and (who-config-my-line-only config) (null ttyname))
      (return-from scan-entries nil))

    (let ((*boottime* most-negative-fixnum))
      (dolist (entry entries)
        (let ((ut-type (utmp-entry-ut-type entry)))
          (when (or (not (who-config-my-line-only config))
                    (%str-endswith-p (utmp-entry-ut-line entry) ttyname))
            (cond
              ((and (who-config-need-users config) (user-process-p entry))
               (print-user config entry))
              ((and (who-config-need-runlevel config) (= ut-type +run-lvl+))
               (print-runlevel config entry))
              ((and (who-config-need-boottime config) (= ut-type +boot-time+))
               (print-boottime config entry))
              ((and (who-config-need-clockchange config) (= ut-type +new-time+))
               (print-clockchange config entry))
              ((and (who-config-need-initspawn config) (= ut-type +init-process+))
               (print-initspawn config entry))
              ((and (who-config-need-login config) (= ut-type +login-process+))
               (print-login config entry))
              ((and (who-config-need-deadprocs config) (= ut-type +dead-process+))
               (print-deadprocs config entry))))
          (when (= ut-type +boot-time+)
            (setf *boottime* (utmp-entry-ut-tv-sec entry))))))))


;;; list-entries-who (-q)

;; Mirrors who.c's list_entries_who
(defun list-entries-who (entries)
  "Print each USER_PROCESS username space-separated on one line, then
   `# users=N` on its own line."
  (let ((count 0)
        (first t))
    (declare (type fixnum count))
    (dolist (entry entries)
      (when (user-process-p entry)
        (unless first (write-char #\Space))
        (setf first nil)
        (write-string (extract-trimmed-name entry))
        (incf count)))
    (format t "~%# users=~d~%" count)))

(defun who (config filename check-pids)
  "Read FILENAME and run the appropriate display path. Mirrors who.c's
   who().  A file that cannot be read has no records."
  (let ((*idle-now* nil)
        (entries (read-utmp filename :check-pids check-pids
                                     :user-process-only
                                     (who-config-short-list config))))
    (if (who-config-short-list config)
        (list-entries-who entries)
        (scan-entries config entries))
    (values)))

;;; driver.cl ends here
