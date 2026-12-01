;;; main.cl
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

;;; Entry point.

;;; Code:

(in-package :stty)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("stty" :error-code +exit-failure+)
  (let ((config (parse-cli-args (rest sb-ext:*posix-argv*))))
    (ecase (stty-config-action config)
      (:help
       (out-push-string (with-output-to-string (s) (print-help s)))
       (out-flush)
       0)
      (:version
       (out-push-string (with-output-to-string (s) (print-version s)))
       (out-flush)
       0)
      (:run (run config)))))

;;; main.cl ends here
