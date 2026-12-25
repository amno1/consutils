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

(defvar *idle-now* nil
  "When bound, cached current Unix timestamp for IDLE-STRING during a run; NIL
reads the current time per call.")

(defun create-fullname (gecos-name user-name &key end)
  "Expand each '&' in GECOS-NAME (up to END) to USER-NAME with its first
character capitalized."
  (with-cstrings (gecos-name user-name)
    (let ((limit (or end (length gecos-name))))
      (with-output-to-string (out)
        (loop for i below limit
              for ch = (char gecos-name i)
              do (if (char= ch #\&)
                     (when (plusp (length user-name))
                       (let ((first-ch (char user-name 0)))
                         (write-char
                          (if (lowercase-char-p first-ch :ascii)
                              (char-upcase first-ch)
                              first-ch)
                          out)
                         (write-string user-name out :start 1)))
                     (write-char ch out)))))))

(defun %gecos-fullname (pw)
  (let* ((gecos (cstr (user-entry-gecos pw)))
         (comma (position #\, gecos)))
    (create-fullname gecos (user-entry-name pw) :end comma)))

(defun idle-string (when)
  "Format idle duration since WHEN: spaces (<60s), HH:MM (<24h), or <days>d."
  (let* ((now (or *idle-now* (- (get-universal-time) +unix-to-universal+)))
         (seconds-idle (- now when)))
    (cond
      ((< seconds-idle 60) "     ")
      ((< seconds-idle (* 24 60 60))
       (multiple-value-bind (hours rem) (floor seconds-idle 3600)
         (format nil "~2,'0d:~2,'0d" hours (floor rem 60))))
      (t
       (format nil "~dd" (floor seconds-idle (* 24 60 60)))))))

(defun time-string (unix-seconds iso-p)
  "Format UNIX-SECONDS as `%Y-%m-%d %H:%M' if ISO-P, else `%b %e %H:%M'."
  (format-local-time unix-seconds
                     (if iso-p "%Y-%m-%d %H:%M" "%b %e %H:%M")))

(defvar *fullnames* nil
  "NIL, or a table of the full names found so far, by user name.")

(defun %user-fullname (user)
  "Return the full name of USER, or NIL if there is no such user."
  (multiple-value-bind (name found)
      (if *fullnames* (gethash user *fullnames*) (values nil nil))
    (if found
        name
        (let* ((pw (lookup-pwnam user))
               (fullname (and pw (%gecos-fullname pw))))
          (when *fullnames*
            (setf (gethash user *fullnames*) fullname))
          fullname))))

(defun print-heading (config iso-p &optional (stream *standard-output*))
  (format stream "~8a~@[ ~19a~] ~9a~@[ ~6a~] ~va~@[ ~a~]~%"
          "Login"
          (and (pinky-config-include-fullname-p config) "Name")
          " TTY"
          (and (pinky-config-include-idle-p config) "Idle")
          (if iso-p 16 12) "When"
          (and (pinky-config-include-where-p config) "Where")))

(defun %short-fullname (user)
  "Return USER's full name truncated to 19 chars, or centered \"???\" if
absent."
  (let ((fullname (%user-fullname user)))
    (cond ((null fullname) "        ???")
          ((> (length fullname) 19) (subseq fullname 0 19))
          (t fullname))))

(defun print-short-entry
    (config entry iso-p &optional (stream *standard-output*))
  (multiple-value-bind (mode atime)
      (utmp-line-status (utmp-entry-ut-line entry))
    (let* ((user (utmp-entry-ut-user entry))
           (line (utmp-entry-ut-line entry))
           (mesg (if mode
                     (if (plusp (logand mode #o020)) #\Space
                         #\*)
                     #\?))
           (last-change (or atime 0))
           (host (utmp-entry-ut-host entry)))
      (multiple-value-bind (machine display)
          (if (and (pinky-config-include-where-p config) (plusp (length host)))
              (split-host host (pinky-config-do-lookup-p config))
              (values nil nil))
        (format stream "~8a~@[ ~19a~] ~c~8a~@[ ~6a~] ~a~@[ ~a~]~@[:~a~]~%"
                user
                (when (pinky-config-include-fullname-p config)
                  (%short-fullname user))
                mesg line
                (when (pinky-config-include-idle-p config)
                  (if (zerop last-change)
                      "?????"
                      (idle-string last-change)))
                (time-string (utmp-entry-ut-tv-sec entry) iso-p)
                machine display)))))

(defun %dotfile-external-format (stream)
  "Choose the dotfile external format matching STREAM's output encoding."
  (let* ((target (if (typep stream 'synonym-stream)
                     (symbol-value (synonym-stream-symbol stream))
                     stream))
         (fmt (ignore-errors (stream-external-format target))))
    (if (member (if (consp fmt) (car fmt) fmt) '(:latin-1 :iso-8859-1))
        :latin-1
        '(:utf-8 :replacement #\?))))

(defun %cat-dotfile (header home file &optional (stream *standard-output*))
  "If the file FILE of the directory HOME can be read, print HEADER and the
file."
  (let ((path (concatenate 'string home "/" file)))
    (handler-case
        (with-open-file
            (in (sb-ext:parse-native-namestring path)
                :external-format (%dotfile-external-format stream))
          (let* ((buffer (make-string 4096))
                 (n (read-sequence buffer in)))
            (write-string header stream)
            (loop while (plusp n)
                  do (write-string buffer stream :end n)
                     (setf n (read-sequence buffer in)))))
      ;; Like pinky, print nothing about a file that cannot be read.
      ((or file-error stream-error) () nil))))

(defun print-long-entry (config name &optional (stream *standard-output*))
  (let ((pw (lookup-pwnam name)))
    (format stream "Login name: ~28aIn real life: " name)
    (unless pw
      (format stream " ???~%")
      (return-from print-long-entry nil))
    (format stream " ~a~%" (%gecos-fullname pw))
    (let ((dir (user-entry-dir pw))
          (shell (user-entry-shell pw)))
      (when (pinky-config-include-home-shell-p config)
        (format stream "Directory: ~29aShell:  ~a~%" dir shell))
      (when (pinky-config-include-project-p config)
        (%cat-dotfile "Project: " dir ".project" stream))
      (when (pinky-config-include-plan-p config)
        (%cat-dotfile #.(format nil "Plan:~%") dir ".plan" stream))
      (terpri stream))))

;;; api.cl ends here
