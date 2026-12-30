;;; cli-options.cl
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

;;; The usage and version texts of hostid.

;;; Code:

(in-package #:hostid.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]
Print the numeric identifier (in hexadecimal) for the current host.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("hostid")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "hostid" "Jim Meyering" stream))

;;; cli-options.cl ends here
