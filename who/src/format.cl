;;; format.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; print-line and the seven per-record-type printers. Each takes a
;;; WHO-CONFIG (defined in driver.cl) and writes to *standard-output*.

;;; Code:

(in-package :who.api)

(declaim (optimize (speed 3) (safety 1)))

(defun %pad (string width &key (align :left) (pad-char #\Space))
  "Pad STRING to WIDTH using PAD-CHAR. :LEFT left-justifies (trailing
   pad); :RIGHT right-justifies (leading pad)."
  (declare (type string string)
           (type fixnum width))
  (let ((len (length string)))
    (if (>= len width)
        string
        (let ((pad (make-string (- width len) :initial-element pad-char)))
          (ecase align
            (:left  (concatenate 'string string pad))
            (:right (concatenate 'string pad string)))))))

;; Mirrors who.c's print_line
(defun print-line (config user state line time-str idle pid comment exit-str)
  "Emit one formatted who line."

  ;; mesg column: 2 chars, second is STATE (or space if include_mesg off)
  ;; The line is built from strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (user)
    (let* ((short-output (who-config-short-output config))
           (include-idle (who-config-include-idle config))
           (include-mesg (who-config-include-mesg config))
           (include-exit (who-config-include-exit config))
           (time-width   (who-config-time-format-width config))

           (user-field (or user "   ."))

           (mesg-field (if include-mesg
                           (concatenate 'string " " (string state))
                           ""))

           (line-field (%pad line 12))

           (time-field (%pad time-str time-width))

           (idle-field (if (and include-idle
                                (not short-output)
                                (< (length idle) 7))
                           (concatenate 'string " " (%pad idle 6))
                           ""))

           (pid-field (if (and (not short-output)
                               (< (length pid) 12))
                          (concatenate 'string " " (%pad pid 10 :align :right))
                          ""))

           (comment-field (%pad comment 8))

           (exit-field (if include-exit
                           (concatenate 'string " " (%pad exit-str 12))
                           ""))

           (raw (concatenate 'string
                             (%pad user-field 8)
                             mesg-field
                             " " line-field
                             " " time-field
                             idle-field
                             pid-field
                             " " comment-field
                             exit-field)))
      ;; Strip trailing spaces.
      (let* ((end (length raw))
             (trimmed-end (loop while (and (> end 0)
                                           (char= (char raw (1- end)) #\Space))
                                do (decf end)
                                finally (return end))))
        (write-line (subseq raw 0 trimmed-end))))))


;;; Per-record printers

;; Mirrors who.c's `char *space = strchr (line, ' ')'
(declaim (inline %find-space-after))
(defun %find-space-after (line)
  "If ut_line contains a space, return the substring after it; otherwise
   LINE itself."
  (with-cstrings (line)
    (let ((pos (position #\Space line)))
      (if pos (subseq line (1+ pos)) line))))

(defun %stat-tty (line)
  "Stat the device named by ut_line. If LINE is absolute, stat it
   directly; otherwise treat it as relative to /dev. Return the STAT
   object or NIL."
  (with-cstrings (line)
    (handler-case
        (if (and (plusp (length line)) (char= (char line 0) #\/))
            (sb-posix:stat line)
            (sb-posix:stat (concatenate 'string "/dev/" line)))
      (error () nil))))

;; Mirrors who.c's host formatting branch
(defun %host-string (config entry)
  "Return the parenthesised host string for ENTRY's ut_host, honouring
   --lookup."
  (let ((raw (utmp-entry-ut-host entry)))
    (if (zerop (length raw))
        ""
        (let* ((colon (position #\: raw))
               (host-part (if colon (subseq raw 0 colon) raw))
               (display (if colon (subseq raw (1+ colon)) nil))
               (host (if (and (plusp (length host-part))
                              (who-config-do-lookup config))
                         (or (%canon-host host-part) host-part)
                         host-part)))
          (if display
              (format nil "(~a:~a)" host display)
              (format nil "(~a)" host))))))

(defun %canon-host (host)
  "Attempt a forward-verified reverse DNS lookup of HOST. Returns NIL
   when sb-bsd-sockets is unavailable or any lookup step fails — the
   caller then falls back to the raw host, matching GNU's behaviour
   when canon_host returns NULL."
  ;; The resolver is looked up by name at run time.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (progn
        (require :sb-bsd-sockets nil)
        (unless (find-package :sb-bsd-sockets)
          (return-from %canon-host nil))
        (let* ((gethostbyname
                 (find-symbol "GET-HOST-BY-NAME" :sb-bsd-sockets))
               (gethostbyaddr
                 (find-symbol "GET-HOST-BY-ADDRESS" :sb-bsd-sockets))
               (host-ent-addr
                 (find-symbol "HOST-ENT-ADDRESS" :sb-bsd-sockets))
               (host-ent-name
                 (find-symbol "HOST-ENT-NAME" :sb-bsd-sockets)))
          (unless (and gethostbyname gethostbyaddr host-ent-addr host-ent-name)
            (return-from %canon-host nil))
          (let* ((addr1 (funcall host-ent-addr (funcall gethostbyname host)))
                 (rev   (funcall gethostbyaddr addr1))
                 (name  (funcall host-ent-name rev))
                 (addr2 (funcall host-ent-addr (funcall gethostbyname name))))
            (when (equalp addr1 addr2)
              name))))
    (error () nil)))

(defun print-user (config entry)
  "Print a USER_PROCESS entry. Mirrors who.c's print_user."
  ;; stat results come from sb-posix.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((line-raw (utmp-entry-ut-line entry))
         (line-stat-name (%find-space-after line-raw))
         (st (%stat-tty line-stat-name))
         (mesg (if st
                   (if (is-tty-writable-p (sb-posix:stat-mode st)) #\+ #\-)
                   #\?))
         (last-change (if st (sb-posix:stat-atime st) 0))
         (boottime *boottime*)
         (idlestr (if (plusp last-change)
                      (idle-string last-change boottime)
                      "  ?"))
         (pidstr (if (plusp (utmp-entry-ut-pid entry))
                     (format nil "~d" (utmp-entry-ut-pid entry))
                     "")))
    (print-line config
                (utmp-entry-ut-user entry)
                mesg
                line-raw
                (time-string entry (who-config-time-format config))
                idlestr
                pidstr
                (%host-string config entry)
                "")))

(defun print-boottime (config entry)
  (print-line config "" #\Space "system boot"
              (time-string entry (who-config-time-format config))
              "" "" "" ""))

(defun %make-id-equals-comment (entry)
  (format nil "id=~a" (utmp-entry-ut-id entry)))

(defun print-deadprocs (config entry)
  (print-line config "" #\Space
              (utmp-entry-ut-line entry)
              (time-string entry (who-config-time-format config))
              ""
              (format nil "~d" (utmp-entry-ut-pid entry))
              (%make-id-equals-comment entry)
              (format nil "term=~d exit=~d"
                      (utmp-entry-ut-term entry)
                      (utmp-entry-ut-exit entry))))

(defun print-login (config entry)
  (print-line config "LOGIN" #\Space
              (utmp-entry-ut-line entry)
              (time-string entry (who-config-time-format config))
              ""
              (format nil "~d" (utmp-entry-ut-pid entry))
              (%make-id-equals-comment entry)
              ""))

(defun print-initspawn (config entry)
  (print-line config "" #\Space
              (utmp-entry-ut-line entry)
              (time-string entry (who-config-time-format config))
              ""
              (format nil "~d" (utmp-entry-ut-pid entry))
              (%make-id-equals-comment entry)
              ""))

(defun print-clockchange (config entry)
  (print-line config "" #\Space "clock change"
              (time-string entry (who-config-time-format config))
              "" "" "" ""))

(defun print-runlevel (config entry)
  (let* ((pid (utmp-entry-ut-pid entry))
         (last (ldb (byte 8 8) pid))
         (curr (ldb (byte 8 0) pid))
         (last-char (if (= last (char-code #\N))
                        #\S
                        (code-char last)))
         (comment (if (and (char>= last-char #\Space)
                           (char< last-char #\Rubout))
                      (format nil "last=~c" last-char)
                      "")))
    (print-line config "" #\Space
                (format nil "run-level ~c" (code-char curr))
                (time-string entry (who-config-time-format config))
                "" "" comment "")))

(defun print-heading (config)
  (print-line config "NAME" #\Space "LINE" "TIME"
              "IDLE" "PID" "COMMENT" "EXIT"))

;;; format.cl ends here
