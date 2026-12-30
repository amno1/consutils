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

;;; Entry point. Selects uname vs arch mode from argv[0]'s basename
;;; (mirroring the two binaries built from uname.c).

;;; Code:

(in-package #:uname.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %output (config)
  "Print what CONFIG asks for; return the exit status."
  (declare (type uname-config config))
  ;; Default when no option selected anything: -s.
  ;; In arch mode parse-arch-cli already populated :machine.
  (output-uname (or (uname-config-fields config) '(:sysname))
                :labeled (uname-config-labeled config)
                :all-p (uname-config-all-p config))
  0)

(define-main ("uname")
  (let* ((mode (if (equal *program-name* "arch") :arch :uname))
         (config (parse-cli-args (rest sb-ext:*posix-argv*) :mode mode)))
    (case (uname-config-action config)
      (:help    (print-help *standard-output* mode) 0)
      (:version (print-version *standard-output* mode) 0)
      (t (%output config)))))

;;; main.cl ends here
