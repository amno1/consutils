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

(defvar *idle-now* nil
  "Cached current Unix timestamp for idle-string, mirroring pinky.c's static
now.")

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
  (format-local-time unix-seconds
                     (if iso-p "%Y-%m-%d %H:%M" "%b %e %H:%M")))

(defvar *fullnames* nil
  "NIL, or a table of the full names found so far, by user name.")

(defun %user-fullname (user)
  "Return the full name of USER, or NIL if there is no such user."
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (name found)
      (if *fullnames* (gethash user *fullnames*) (values nil nil))
    (if found
        name
        (let* ((pw (lookup-pwnam user))
               (fullname (and pw (%gecos-fullname pw))))
          (when *fullnames*
            (setf (gethash user *fullnames*) fullname))
          fullname))))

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

(defun %print-where (config host)
  "Print the ut_host HOST after a blank."
  (declare (type string host))
  ;; The host is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (machine display)
      (split-host host (pinky-config-do-lookup-p config))
    (format t " ~a~@[:~a~]" machine display)))

(defun print-short-entry (config entry iso-p)
  ;; Entries are formatted from strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((user (utmp-entry-ut-user entry))
         (line (utmp-entry-ut-line entry))
         (st (utmp-line-status line))
         (mesg (if st
                   (if (plusp (logand (sb-posix:stat-mode st) #o020)) #\Space
                       #\*)
                   #\?))
         (last-change (if st (sb-posix:stat-atime st) 0))
         (host (utmp-entry-ut-host entry)))
    (format t "~8a" user)
    (when (pinky-config-include-fullname-p config)
      (let ((fullname (%user-fullname user)))
        (if fullname
            (format t " ~19a" (subseq fullname 0 (min 19 (length fullname))))
            (format t " ~19@a" "        ???"))))
    (format t " ~c~8a" mesg line)
    (when (pinky-config-include-idle-p config)
      (format t " ~6a" (if (zerop last-change)
                           "?????"
                           (idle-string last-change))))
    (format t " ~a" (time-string (utmp-entry-ut-tv-sec entry) iso-p))
    (when (and (pinky-config-include-where-p config) (plusp (length host)))
      (%print-where config host))
    (terpri)))

(defun %cat-dotfile (header home file)
  "If the file FILE of the directory HOME opens, print HEADER and the file."
  ;; Names and contents are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((path (concatenate 'string home "/" file)))
    (handler-case
        (with-open-file
            (in (sb-ext:parse-native-namestring path)
                :external-format (list (name-external-format)
                                       :replacement #\?))
          (write-string header)
          (let ((buffer (make-string 4096)))
            (loop for n = (read-sequence buffer in)
                  while (plusp n)
                  do (write-string buffer *standard-output* :end n))))
      ;; As pinky, say nothing of a file that cannot be read.
      ((or file-error stream-error) () nil))))

(defun print-long-entry (config name)
  ;; Entries are formatted from strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pw (lookup-pwnam name)))
    (format t "Login name: ~28aIn real life: " name)
    (unless pw
      (format t " ???~%")
      (return-from print-long-entry nil))
    (format t " ~a~%" (%gecos-fullname pw))
    (let ((dir (sb-posix:passwd-dir pw))
          (shell (sb-posix:passwd-shell pw)))
      (when (pinky-config-include-home-shell-p config)
        (format t "Directory: ~29aShell:  ~a~%" dir shell))
      (when (pinky-config-include-project-p config)
        (%cat-dotfile "Project: " dir ".project"))
      (when (pinky-config-include-plan-p config)
        (%cat-dotfile (format nil "Plan:~%") dir ".plan"))
      (terpri))))
;;; api.cl ends here
