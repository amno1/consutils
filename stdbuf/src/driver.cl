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

;;; Execution driver for stdbuf.

;;; Code:

(in-package #:stdbuf.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config)
  "Configure _STDBUF_* and LD_PRELOAD, then exec COMMAND."
  (multiple-value-bind (any-set err kv)
      (set-libstdbuf-options (stdbuf-config-input-mode config)
                             (stdbuf-config-output-mode config)
                             (stdbuf-config-error-mode config))
    (when err
      (diag-errno err "failed to update the environment with ~a"
                  (quote-arg kv))
      (return-from run +exit-canceled+))
    (unless any-set
      (diag "you must specify a buffering mode option")
      (return-from run +exit-canceled+)))
  (let* ((prog-path (find-program-path *invocation-name*))
         (lib-path (locate-libstdbuf prog-path)))
    (unless lib-path
      (diag "failed to find ~a" (quote-arg *lib-name*))
      (return-from run +exit-canceled+))
    (multiple-value-bind (err kv) (set-ld-preload lib-path)
      (when err
        (diag-errno err "failed to update the environment with ~a"
                    (quote-arg kv))
        (return-from run +exit-canceled+))))
  (let* ((cmd (stdbuf-config-command config))
         (err (exec-command cmd)))
    (diag-errno err "failed to run command ~a"
                (quote-arg (first cmd)))
    (if (= err sb-posix:enoent)
        +exit-enoent+
        +exit-cannot-invoke+)))

;;; driver.cl ends here
