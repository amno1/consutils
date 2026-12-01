;;; driver.cl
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

;;; Driver for pinky.

;;; Code:

(in-package :pinky.api)

(declaim (optimize (speed 3) (safety 1)))

(defun %short-pinky (config utmp-file)
  (let ((entries
          (handler-case
              (remove "" (read-utmp utmp-file :user-process-only t)
                      :key #'utmp-entry-ut-user :test #'string=)
            (sb-posix:syscall-error (e)
              (diag-errno (sb-posix:syscall-errno e) "~a"
                          (quotef-arg utmp-file))
              (return-from %short-pinky +exit-failure+))
            (error (e)
              (diag "~a" e)
              (return-from %short-pinky +exit-failure+))))
        (iso-p (hard-locale-time-p))
        (users (pinky-config-users config)))
    (setf *idle-now* nil)
    (when (pinky-config-include-heading-p config)
      (print-heading config iso-p))
    (dolist (entry entries)
      (when (or (null users)
                (member (utmp-entry-ut-user entry) users :test #'string=))
        (print-short-entry config entry iso-p)))
    (finish-output)
    0))

(defun %long-pinky (config)
  (dolist (user (pinky-config-users config))
    (print-long-entry config user))
  (finish-output)
  0)

(defun run (config &optional (utmp-file +utmp-file+))
  "Execute pinky according to CONFIG; returns 0 on success, 1 on failure."
  (if (pinky-config-short-format-p config)
      (%short-pinky config utmp-file)
      (%long-pinky config)))
;;; driver.cl ends here
