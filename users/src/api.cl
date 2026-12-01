;;; api.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Pure transformation: collect trimmed ut_user strings from USER_PROCESS
;;; records and sort them.

;;; Code:

(in-package :users.api)

(declaim (optimize (speed 3) (safety 1)))

(defun extract-trimmed-name (entry)
  "Return ut_user with trailing spaces and NULs stripped."
  (string-right-trim '(#\Space #\Nul) (cstr (utmp-entry-ut-user entry))))

(defun collect-user-names (entries)
  "Return a sorted list of trimmed user names from all USER_PROCESS
   entries in ENTRIES. Duplicates are preserved — GNU's `users' does not
   deduplicate, so a user with two logins appears twice."
  (let ((names nil))
    (dolist (e entries)
      (when (= (utmp-entry-ut-type e) +user-process+)
        (push (extract-trimmed-name e) names)))
    (sort names #'string<)))

;;; api.cl ends here
