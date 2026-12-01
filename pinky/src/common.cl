;;; common.cl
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

;;; Constants, diagnostics, quoting, and time-epoch helpers for pinky.

;;; Code:

(in-package :pinky.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-failure+ 1)

(defconstant +unix-to-universal+ 2208988800)
(defconstant +lc-time+ 2)
(defconstant +lc-all+ 6)

(defvar *invocation-name* "pinky"
  "argv[0] as typed, which getopt-style diagnostics and usage use.")

(defstruct (pinky-config (:copier nil))
  (action :run :type (member :run :help :version))
  (short-format-p t :type boolean)
  (include-heading-p t :type boolean)
  (include-fullname-p t :type boolean)
  (include-where-p t :type boolean)
  (include-idle-p t :type boolean)
  (include-project-p t :type boolean)
  (include-plan-p t :type boolean)
  (include-home-shell-p t :type boolean)
  (do-lookup-p nil :type boolean)
  (users nil :type list))

;;; common.cl ends here
