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

(in-package :stdbuf)

(declaim (optimize (speed 3) (safety 1)))

(defun %write-text (print)
  "Write what PRINT writes on a stream to standard output; return the exit
status."
  (declare (type function print))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (write-all 1 (system-octets
                           (with-output-to-string (s)
                             (funcall print s))))))
    (cond (err (diag-errno err "write error") +exit-canceled+)
          (t 0))))

(define-main ("stdbuf" :error-code +exit-canceled+)
  (let ((config (parse-cli-args (rest sb-ext:*posix-argv*))))
    (ecase (stdbuf-config-action config)
      (:help    (%write-text #'print-help))
      (:version (%write-text #'print-version))
      (:run     (run config)))))

;;; main.cl ends here
