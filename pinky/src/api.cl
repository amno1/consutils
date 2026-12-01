;;; api.cl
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

;;; Fullname GECOS expansion, idle/time formatters, DNS lookup, TTY stat,
;;; and short/long entry output for pinky.

;;; Code:

(in-package :pinky.api)

(declaim (optimize (speed 3) (safety 1)))

(defparameter +month-abbrevs+
  #("" "Jan" "Feb" "Mar" "Apr" "May" "Jun"
    "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defvar *idle-now* nil
  "Cached current Unix timestamp for idle-string, mirroring pinky.c's static
now.")

(defun hard-locale-time-p ()
  "Return T iff effective LC_TIME resolves to a non-C/POSIX locale (including
C.UTF-8)."
  (%setlocale +lc-all+ "")
  (let ((loc (let ((l (%setlocale +lc-time+ nil))) (and l (cstr l)))))
    (declare (type (or null cstring) loc))
    (not (or (null loc)
             (zerop (length loc))
             (string= loc "C")
             (string= loc "POSIX")))))

(defun create-fullname (gecos-name user-name)
  "Expand each '&' in GECOS-NAME to USER-NAME with its first character
capitalized."
  (with-cstrings (gecos-name user-name)
    (with-output-to-string (out)
      (loop for ch across gecos-name
            do (if (char= ch #\&)
                   (when (plusp (length user-name))
                     (let ((first-ch (char user-name 0)))
                       (write-char
                        (if (and (char>= first-ch #\a) (char<= first-ch #\z))
                            (char-upcase first-ch)
                            first-ch)
                        out)
                       (write-string user-name out :start 1)))
                   (write-char ch out))))))

(defun %gecos-fullname (pw)
  (let* ((gecos (cstr (sb-posix:passwd-gecos pw)))
         (comma (position #\, gecos))
         (prefix (if comma (subseq gecos 0 comma) gecos)))
    (create-fullname prefix (sb-posix:passwd-name pw))))

(defun idle-string (when)
  "Format idle duration since WHEN: spaces (<60s), HH:MM (<24h), or <days>d."
  (declare (type (signed-byte 62) when))
  ;; Times are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless *idle-now*
    (setf *idle-now* (- (get-universal-time) +unix-to-universal+)))
  (let ((seconds-idle (- *idle-now* when)))
    (cond
      ((< seconds-idle 60) "     ")
      ((< seconds-idle (* 24 60 60))
       (format nil "~2,'0d:~2,'0d"
               (floor seconds-idle 3600)
               (floor (mod seconds-idle 3600) 60)))
      (t
       (format nil "~dd" (floor seconds-idle (* 24 60 60)))))))

(defun time-string (unix-seconds iso-p)
  "Format UNIX-SECONDS as `%Y-%m-%d %H:%M' if ISO-P, else `%b %e %H:%M'."
  (declare (type (signed-byte 62) unix-seconds))
  ;; Calendar fields come from DECODE-UNIVERSAL-TIME and are formatted
  ;; generically.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (sec min hour date month year)
      (decode-universal-time (+ unix-seconds +unix-to-universal+))
    (declare (ignore sec))
    (if iso-p
        (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d" year month date hour
                min)
        (format nil "~a ~2d ~2,'0d:~2,'0d"
                (aref +month-abbrevs+ month) date hour min))))

(defun %stat-tty (ut-line)
  ;; stat results come from sb-posix.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (ut-line)
    (let* ((space (position #\Space ut-line))
           (line (if space (subseq ut-line (1+ space)) ut-line))
           (path (if (and (plusp (length line)) (char= (char line 0) #\/))
                     line
                     (concatenate 'string "/dev/" line))))
      (handler-case
          (sb-posix:stat path)
        (sb-posix:syscall-error () nil)))))

(defun %canon-host (host)
  "Attempt forward-verified reverse DNS lookup via sb-bsd-sockets, or return
NIL."
  (handler-case
      (let* ((ent1 (sb-bsd-sockets:get-host-by-name host))
             (addr1 (sb-bsd-sockets:host-ent-address ent1))
             (rev (sb-bsd-sockets:get-host-by-address addr1))
             (name (sb-bsd-sockets:host-ent-name rev))
             (ent2 (sb-bsd-sockets:get-host-by-name name))
             (addr2 (sb-bsd-sockets:host-ent-address ent2)))
        (when (equalp addr1 addr2)
          name))
    (error () nil)))

(defun %pad-left-or-full (str width)
  (declare (type fixnum width))
  ;; Strings are padded with FORMAT.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let ((n (length str)))
      (if (< n width)
          (format nil "~va" width str)
          str))))

(defun %pad-trunc (str width)
  (declare (type fixnum width))
  ;; Strings are padded with FORMAT.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let ((n (length str)))
      (cond ((= n width) str)
            ((> n width) (subseq str 0 width))
            (t (format nil "~va" width str))))))

(defun print-heading (config iso-p)
  (let ((time-width (if iso-p 16 12)))
    (format t "~8a" "Login")
    (when (pinky-config-include-fullname-p config)
      (format t " ~19a" "Name"))
    (format t " ~9a" " TTY")
    (when (pinky-config-include-idle-p config)
      (format t " ~6a" "Idle"))
    (format t " ~va" time-width "When")
    (when (pinky-config-include-where-p config)
      (format t " ~a" "Where"))
    (terpri)))

(defun print-short-entry (config entry iso-p)
  ;; Entries are formatted from strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((user (utmp-entry-ut-user entry))
         (line (utmp-entry-ut-line entry))
         (st (%stat-tty line))
         (mesg (if st
                   (if (plusp (logand (sb-posix:stat-mode st) #o020)) #\Space
                       #\*)
                   #\?))
         (last-change (if st (sb-posix:stat-atime st) 0)))
    (write-string (%pad-left-or-full user 8))
    (when (pinky-config-include-fullname-p config)
      (let ((pw (lookup-pwnam user)))
        (if pw
            (format t " ~a" (%pad-trunc (%gecos-fullname pw) 19))
            (format t " ~19@a" "        ???"))))
    (write-char #\Space)
    (write-char mesg)
    (write-string (%pad-left-or-full line 8))
    (when (pinky-config-include-idle-p config)
      (format t " ~6a" (if (zerop last-change)
                            "?????"
                            (idle-string last-change))))
    (format t " ~a" (time-string (utmp-entry-ut-tv-sec entry) iso-p))
    (when (and (pinky-config-include-where-p config)
               (plusp (length (utmp-entry-ut-host entry))))
      (let* ((raw (utmp-entry-ut-host entry))
             (colon (position #\: raw))
             (host-part (if colon (subseq raw 0 colon) raw))
             (display (when colon (subseq raw (1+ colon))))
             (host (if (and (plusp (length host-part))
                            (pinky-config-do-lookup-p config))
                       (or (%canon-host host-part) host-part)
                       host-part)))
        (write-char #\Space)
        (write-string host)
        (when display
          (write-char #\:)
          (write-string display))))
    (terpri)))

(defun %cat-dotfile (header home file)
  ;; The file is copied through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (file)
    (let ((path (if (and (plusp (length home))
                         (char= (char home (1- (length home))) #\/))
                    (concatenate 'string home file)
                    (concatenate 'string home "/" file))))
      (handler-case
          (with-open-file
              (in path :direction :input :element-type '(unsigned-byte 8))
            (write-string header)
            (finish-output)
            (let ((buf (make-array 4096 :element-type '(unsigned-byte 8))))
              (loop for n = (read-sequence buf in)
                    while (plusp n)
                    do (sb-posix:write 1 (sb-sys:vector-sap buf) n))))
        (error () nil)))))

(defun print-long-entry (config name)
  ;; Entries are formatted from strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pw (lookup-pwnam name)))
    (format t "Login name: ~aIn real life: " (%pad-left-or-full name 28))
    (unless pw
      (format t " ???~%")
      (return-from print-long-entry nil))
    (format t " ~a~%" (%gecos-fullname pw))
    (let ((dir (sb-posix:passwd-dir pw))
          (shell (sb-posix:passwd-shell pw)))
      (when (pinky-config-include-home-shell-p config)
        (format t "Directory: ~aShell:  ~a~%"
                (%pad-left-or-full dir 29) shell))
      (when (pinky-config-include-project-p config)
        (%cat-dotfile "Project: " dir ".project"))
      (when (pinky-config-include-plan-p config)
        (%cat-dotfile (format nil "Plan:~%") dir ".plan"))
      (terpri))))
;;; api.cl ends here
