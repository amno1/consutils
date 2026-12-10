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
  "Read FILENAME and list user names; return 0 on success or 1 if FILENAME
   cannot be read."
  (declare (type string filename))
  ;; The errno is boxed and streams are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (entries errno)
      (read-utmp filename :check-pids check-pids :user-process-only t)
    (cond (errno
           (format error-stream "~a: ~a~@[: ~a~]~%"
                   *program-name* (quotef-arg filename)
                   (and (plusp errno) (strerror errno)))
           (finish-output error-stream)
           1)
          (t
           (list-entries-users entries :stream stream)
           (finish-output stream)
           0))))

;;; driver.cl ends here
