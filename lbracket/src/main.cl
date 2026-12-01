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

;;; Entry point dispatching between `[` (:lbracket) and `test` (:test) via
;;; argv[0].

;;; Code:

(in-package :lbracket)

(declaim (optimize (speed 3) (safety 1)))

(consutils.common:read-names-as-bytes)

(defun main ()
  (sb-ext:disable-debugger)
  (consutils.common:restore-sigpipe)
  (%setlocale +lc-all+ "")
  (let* ((argv0 (the (or null string) (first sb-ext:*posix-argv*)))
         (bname (if (and argv0 (plusp (length argv0)))
                    (consutils.common:program-basename argv0)
                    "["))
         (mode (if (string= bname "test") :test :lbracket)))
    (setf *program-name* bname)
    (let ((status
            (handler-case
                (let ((config (parse-cli-args (rest sb-ext:*posix-argv*) mode)))
                  (ecase (test-config-action config)
                    (:help
                     (let ((err (write-string-fd 1 (with-output-to-string (s)
                                                     (print-help s)))))
                       (if err
                           (progn (diag-errno err "write error") +exit-failure+)
                           0)))
                    (:version
                     (let ((err (write-string-fd 1 (with-output-to-string (s)
                                                     (print-version s)))))
                       (if err
                           (progn (diag-errno err "write error") +exit-failure+)
                           0)))
                    (:eval (run config))))
              (sb-sys:interactive-interrupt () 130)
              (error (e)
                (ignore-errors
                 (diag "~a" e))
                +exit-failure+))))
      (sb-ext:exit :code status :abort t))))

;;; main.cl ends here
