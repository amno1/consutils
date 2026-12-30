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

;;; Execution driver for timeout.

;;; Code:

(in-package #:timeout.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config)
  ;; The durations are boxed double-floats.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (eq (timeout-config-action config) :error)
      +exit-canceled+
      (run-timeout (timeout-config-duration config)
                   (timeout-config-kill-after config)
                   (timeout-config-term-signal config)
                   (timeout-config-foreground-p config)
                   (timeout-config-preserve-status-p config)
                   (timeout-config-verbose-p config)
                   (timeout-config-command config))))

;;; driver.cl ends here
