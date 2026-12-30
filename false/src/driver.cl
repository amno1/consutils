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

;;; Driver for false: prints --help / --version if requested, always returning
;;; 1.

;;; Code:

(in-package #:false.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config &key (out-fd 1))
  "Execute false according to CONFIG; always returns +EXIT-FAILURE+ (1)."
  (let ((action (false-config-action config)))
    (when (or (eq action :help) (eq action :version))
      (let* ((text (with-output-to-string (s)
                     (ecase action
                       (:help (print-help s))
                       (:version (print-version s)))))
             (werr (write-all out-fd (system-octets text))))
        (when werr
          (diag-errno werr "write error"))))
    +exit-failure+))

;;; driver.cl ends here
