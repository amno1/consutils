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
(defun %line-text (config user state line time-str idle pid comment exit-str)
  "The columns CONFIG asks for, trailing spaces included."
  (declare (type string user line time-str idle pid comment exit-str)
           (type character state))
  ;; The columns are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((long (not (who-config-short-output config))))
    (with-output-to-string (out)
      (flet ((column (text width &optional right)
               (let ((pad (max 0 (- width (length text)))))
                 (when right
                   (loop repeat pad do (write-char #\Space out)))
                 (write-string text out)
                 (unless right
                   (loop repeat pad do (write-char #\Space out))))))
        (column user 8)
        (when (who-config-include-mesg config)
          (write-char #\Space out)
          (write-char state out))
        (write-char #\Space out)
        (column line 12)
        (write-char #\Space out)
        (column time-str (who-config-time-format-width config))
        (when (and long (who-config-include-idle config) (< (length idle) 7))
          (write-char #\Space out)
          (column idle 6))
        (when (and long (< (length pid) 12))
          (write-char #\Space out)
          (column pid 10 t))
        (write-char #\Space out)
        (column comment 8)
        (when (who-config-include-exit config)
          (write-char #\Space out)
          (column exit-str 12))))))

(defun print-line (config user state line time-str idle pid comment exit-str)
  "Emit one formatted who line."
  ;; The line is built from strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (write-line (string-right-trim
               " " (%line-text config (or user "   .") state line time-str idle
                               pid comment exit-str))))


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
    ;; An empty name would otherwise find /dev itself.
    (when (zerop (length line))
      (return-from %stat-tty nil))
    (handler-case
        (if (char= (char line 0) #\/)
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

;; struct addrinfo on 64-bit Linux: ai_flags comes first, ai_canonname is at
;; 32, and the whole is 48 bytes.
(defconstant +addrinfo-size+ 48)
(defconstant +ai-canonname-offset+ 32)
(defconstant +ai-canonname+ 2)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("getaddrinfo" %getaddrinfo) sb-alien:int
    (node sb-alien:c-string)
    (service sb-sys:system-area-pointer)
    (hints sb-sys:system-area-pointer)
    (result sb-sys:system-area-pointer))
  (sb-alien:define-alien-routine ("freeaddrinfo" %freeaddrinfo) sb-alien:void
    (list sb-sys:system-area-pointer)))

(defun %canon-host (host)
  "The canonical name of HOST, as gnulib's canon_host finds it, or NIL."
  ;; Pointers and names are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((hints (make-array +addrinfo-size+ :element-type '(unsigned-byte 8)
                                           :initial-element 0))
        (result (make-array 1 :element-type '(unsigned-byte 64)
                              :initial-element 0)))
    (setf (aref hints 0) +ai-canonname+)
    (sb-sys:with-pinned-objects (hints result)
      (when (zerop (%getaddrinfo host (sb-sys:int-sap 0)
                                 (sb-sys:vector-sap hints)
                                 (sb-sys:vector-sap result)))
        (let ((first (sb-sys:int-sap (aref result 0))))
          (unwind-protect
               (sap-byte-string
                (sb-sys:sap-ref-sap first +ai-canonname-offset+))
            (%freeaddrinfo first)))))))

(defun print-user (config entry)
  "Print a USER_PROCESS entry. Mirrors who.c's print_user."
  ;; stat results come from sb-posix.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((line-raw (utmp-entry-ut-line entry))
         ;; The short form shows neither the tty's mode nor its idle time.
         (st (and (or (who-config-include-mesg config)
                      (and (who-config-include-idle config)
                           (not (who-config-short-output config))))
                  (%stat-tty (%find-space-after line-raw))))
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
