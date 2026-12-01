;;; main.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Shared entry point for the base64, base32 and basenc applets.  Each
;;; applet package (see packages-applets.cl) defines a one-line MAIN that
;;; calls RUN-CLI-MAIN with its mode.

;;; Code:

(in-package :basenc.cli)

(declaim (optimize (speed 3) (safety 1)))

(consutils.common:read-names-as-bytes)

(defun %dispatch (config mode)
  "Do what CONFIG asks for and return the exit status."
  (case (basenc-config-action config)
    (:help (print-help *standard-output* mode)
     0)
    (:version (print-version *standard-output* mode)
     0)
    (t (run config))))

(defun run-cli-main (mode default-name)
  "Run the applet MODE (:base64, :base32 or :basenc) and exit the process."
  (sb-ext:disable-debugger)
  (consutils.common:close-substitute-descriptor)
  (consutils.common:restore-sigpipe)
  (consutils.common:initialize-program-name default-name)
  (setf *program-name* consutils.common:*program-name*)
  (handler-case
      (let* ((config (parse-cli-args (rest sb-ext:*posix-argv*) mode))
             (status (%dispatch config mode)))
        (finish-output)
        (sb-ext:exit :code status :abort t))
    (error (e)
      (format *error-output* "~a: ~a~%" *program-name*
              (consutils.common:error-text e))
      (ignore-errors (finish-output *error-output*))
      (sb-ext:exit :code 1 :abort t))))

;;; main.cl ends here
