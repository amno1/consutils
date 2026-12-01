;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Output driver: write the sorted list, space-separated, newline on
;;; the last element. Empty list → nothing (not even a newline), exactly
;;; matching GNU.

;;; Code:

(in-package :users.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *program-name* "users")

;; who.c's list_entries_users: space between entries, newline after the last
(defun list-entries-users (entries &key (stream *standard-output*))
  "Print sorted user names from ENTRIES.
   Empty list prints nothing."
  (let ((names (collect-user-names entries)))
    (loop for (name . rest) on names
          do (write-string name stream)
             (write-char (if rest #\Space #\Newline) stream))
    ;; No finish-output here — caller handles flushing in run/main.
    (values names)))

(defun users-driver (filename check-pids &key (stream *standard-output*)
                                                  (error-stream *error-output*))
  "Read FILENAME and list user names; returns the exit status, 0.  A file that
cannot be read has no users, and ERROR-STREAM is not written to."
  (declare (type string filename) (ignore error-stream))
  (list-entries-users (read-utmp filename :check-pids check-pids
                                          :user-process-only t)
                      :stream stream)
  0)

;;; driver.cl ends here
