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

(consutils.common:read-names-as-bytes)

(defun detect-mode (argv0)
  (declare (type (or null string) argv0))
  (let ((base (if (and argv0 (plusp (length argv0)))
                  (consutils.common:program-basename argv0)
                  "uname")))
    (if (string= base "arch") :arch :uname)))

(defun main ()
  (consutils.common:restore-sigpipe)
  (let* ((argv0 (the (or null string) (first sb-ext:*posix-argv*)))
         (mode  (detect-mode argv0)))
    (setf *program-name* (if (eq mode :arch) "arch" "uname")
          *invocation-name* (if (and argv0 (plusp (length argv0)))
                                argv0
                                *program-name*))
    (handler-case
        (let* ((config (parse-cli-args (rest sb-ext:*posix-argv*) :mode mode))
               (fields (uname-config-fields config))
               (labeled (uname-config-labeled config))
               (all-p   (uname-config-all-p config)))
          ;; Default when no option selected anything: -s.
          ;; In arch mode parse-arch-cli already populated :machine.
          (when (null fields)
            (setf fields '(:sysname)))
          (output-uname fields :labeled labeled :all-p all-p)
          (finish-output)
          (sb-ext:exit :code 0 :abort t))
      (error (e)
        (format *error-output* "~a: ~a~%" *program-name*
                (consutils.common:error-text e))
        (finish-output *error-output*)
        (sb-ext:exit :code 1 :abort t)))))

;;; main.cl ends here
