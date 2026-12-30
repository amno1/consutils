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

;;; Entry point. Preserves inherited signal dispositions (including
;;; SIGPIPE/SIGCHLD).

;;; Code:

(in-package #:timeout.driver)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("timeout" :error-code +exit-canceled+)
  (%setlocale +lc-all+ "")
  (let ((config (parse-cli-args (rest sb-ext:*posix-argv*))))
    (ecase (timeout-config-action config)
      (:help
       (let ((err (write-string-fd 1 (with-output-to-string (s)
                                       (print-help s)))))
         (if err
             (progn (diag-errno err "write error") +exit-canceled+)
             0)))
      (:version
       (let ((err (write-string-fd 1 (with-output-to-string (s)
                                       (print-version s)))))
         (if err
             (progn (diag-errno err "write error") +exit-canceled+)
             0)))
      (:error +exit-canceled+)
      (:run (run config)))))

;;; main.cl ends here
