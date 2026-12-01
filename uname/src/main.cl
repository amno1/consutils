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

(in-package :uname)

(declaim (optimize (speed 3) (safety 1)))
;; TODO: do we need this detect-mode? Isn't it the same as initialize-program-name?
(defun detect-mode (argv0)
  (declare (type (or null string) argv0))
  (let ((base (if (and argv0 (plusp (length argv0)))
                  (program-basename argv0)
                  "uname")))
    (if (string= base "arch") :arch :uname)))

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
  (let* ((mode (detect-mode *invocation-name*))
         (config (parse-cli-args (rest sb-ext:*posix-argv*) :mode mode)))
    (case (uname-config-action config)
      (:help    (print-help :mode mode) 0)
      (:version (print-version *standard-output* mode) 0)
      (t (%output config)))))

;;; main.cl ends here
