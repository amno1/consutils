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

;;; --help and --version, as parse_gnu_standard_options_only takes them:
;;; unknown options are fatal, and any operand is rejected by the caller.

;;; Code:

(in-package #:whoami.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...
Print the user name associated with the current effective user ID.
Same as id -un.

        --help     display this help and exit
        --version  output version information and exit
~%~?" *invocation-name* *help-header* '("whoami")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "whoami" "Richard Mlynarik" stream))

(defun try-help (&optional (stream *error-output*))
  (write-try-help *invocation-name* stream))

;;; cli-options.cl ends here
