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

;;; The usage and version texts of sleep.

;;; Code:

(in-package :sleep)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a NUMBER[SUFFIX]...
  or:  ~a OPTION
Pause for NUMBER seconds, where NUMBER is an integer or floating-point.
SUFFIX may be 's','m','h', or 'd', for seconds, minutes, hours, days.
With multiple arguments, pause for the sum of their values.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *invocation-name* *help-header* '("sleep")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "sleep" "Jim Meyering and Paul Eggert" stream))

;;; cli-options.cl ends here
