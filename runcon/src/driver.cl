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

;;; Driver for runcon.

;;; Code:

(in-package :runcon)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config)
  "Print current SELinux context or set context and execute COMMAND."
  (let ((cmd (runcon-config-command config)))
    (when (null cmd)
      (multiple-value-bind (cur err) (get-current-context)
        (unless cur
          (diag-errno err "failed to get current context")
          (return-from run +exit-canceled+))
        (write-line cur)
        (finish-output)
        (return-from run 0)))
    (let ((compute-p (runcon-config-compute-trans-p config)))
      (apply-selinux-context (runcon-config-role config)
                             (runcon-config-type config)
                             (runcon-config-user config)
                             (runcon-config-range config)
                             compute-p
                             (runcon-config-context config)
                             (first cmd))
      (let ((err (exec-command cmd compute-p)))
        (diag-errno err "~a" (quote-arg (first cmd)))
        (if (= err sb-posix:enoent)
            +exit-enoent+
            +exit-cannot-invoke+)))))

;;; driver.cl ends here
