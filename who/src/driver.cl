;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; The driver: SCAN-ENTRIES, LIST-ENTRIES-WHO, WHO.

;;; Code:

(in-package :who.api)

(declaim (optimize (speed 3) (safety 1)))


;;; TTY name for -m

(defun %dev-offset (path)
  "Return 5 if PATH begins with \"/dev/\", otherwise 0."
  (declare (type string path))
  (with-cstrings (path)
    (if (and (>= (length path) 5)
             (string= path "/dev/" :end1 5))
        5
        0)))

(defun %stdin-tty-name ()
  "Return ttyname(STDIN_FILENO) with the /dev/ prefix stripped, or NIL."
  (let ((full (let ((f (%ttyname 0))) (and f (cstr f)))))
    (when full
      (let ((start (%dev-offset full)))
        (if (plusp start)
            (subseq full start)
            full)))))

(defun %same-tty-p (ut-line ttyname)
  "Return true if UT-LINE (with optional \"/dev/\" prefix) equals TTYNAME."
  (declare (type string ut-line ttyname))
  (with-cstrings (ut-line ttyname)
    (string= ut-line ttyname :start1 (%dev-offset ut-line))))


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
                    (%same-tty-p (utmp-entry-ut-line entry) ttyname))
            (cond
              ((and (who-config-need-users config) (user-process-p entry))
               (print-user config entry))
              ((and (who-config-need-runlevel config) (= ut-type +run-lvl+))
               (print-runlevel config entry))
              ((and (who-config-need-boottime config) (= ut-type +boot-time+))
               (print-boottime config entry))
              ((and (who-config-need-clockchange config)
                    (= ut-type +new-time+))
               (print-clockchange config entry))
              ((and (who-config-need-initspawn config)
                    (= ut-type +init-process+))
               (print-initspawn config entry))
              ((and (who-config-need-login config) (= ut-type +login-process+))
               (print-login config entry))
              ((and (who-config-need-deadprocs config)
                    (= ut-type +dead-process+))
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

(defun apply-who-option (config key)
  "Record option KEY in CONFIG.  Return :ASSUMPTIONS-OFF if it picks what to
list."
  (case key
    (#\a
     (setf (who-config-need-boottime config) t
           (who-config-need-deadprocs config) t
           (who-config-need-login config) t
           (who-config-need-initspawn config) t
           (who-config-need-runlevel config) t
           (who-config-need-clockchange config) t
           (who-config-need-users config) t
           (who-config-include-mesg config) t
           (who-config-include-idle config) t
           (who-config-include-exit config) t)
     :assumptions-off)
    (#\b (setf (who-config-need-boottime config) t) :assumptions-off)
    (#\d (setf (who-config-need-deadprocs config) t
               (who-config-include-idle config) t
               (who-config-include-exit config) t)
     :assumptions-off)
    (#\H (setf (who-config-include-heading config) t) :no-change)
    (#\l (setf (who-config-need-login config) t
               (who-config-include-idle config) t)
     :assumptions-off)
    (#\m (setf (who-config-my-line-only config) t) :no-change)
    (#\p (setf (who-config-need-initspawn config) t) :assumptions-off)
    (#\q (setf (who-config-short-list config) t) :no-change)
    (#\r (setf (who-config-need-runlevel config) t
               (who-config-include-idle config) t)
     :assumptions-off)
    (#\s (setf (who-config-short-output config) t) :no-change)
    (#\t (setf (who-config-need-clockchange config) t) :assumptions-off)
    ((#\T #\w) (setf (who-config-include-mesg config) t) :no-change)
    (#\u (setf (who-config-need-users config) t
               (who-config-include-idle config) t)
     :assumptions-off)
    (:lookup (setf (who-config-do-lookup config) t) :no-change)
    ;; Left to the caller, which prints and returns.
    ((:help :version) key)))

(defun finish-who-config (config assumptions)
  "Set the settings of CONFIG that depend on all the options together."
  ;; -a clears SHORT-OUTPUT; default from `assumptions' is users+short.
  (when assumptions
    (setf (who-config-need-users config) t
          (who-config-short-output config) t))

  ;; include_exit forces long output.
  (when (who-config-include-exit config)
    (setf (who-config-short-output config) nil))

  ;; Time-format selection.
  (if (hard-locale-time-p)
      (setf (who-config-time-format config) "%Y-%m-%d %H:%M"
            (who-config-time-format-width config) 16)
      (setf (who-config-time-format config) "%b %e %H:%M"
            (who-config-time-format-width config) 12)))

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
