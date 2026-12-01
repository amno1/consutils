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

;;; Output driver. RUN does not exit the process; it returns the exit
;;; status so library callers can inspect it.

;;; Code:

(in-package :true)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (mode &optional (stream *standard-output*))
  "Print help text appropriate to MODE."
  (let* ((name (mode-program-name mode))
         (description (if (eq mode :true)
                          "Exit with a status code indicating success."
                          "Exit with a status code indicating failure.")))
    (format stream
            "Usage: ~a [ignored command line arguments]~%~
             ~4@Ti:  ~a OPTION~%~
             ~a~%~%~
             ~4@TMandatory arguments to long options are mandatory for short ~
             options too.~%~
             ~8@T--help     display this help and exit~%~
             ~8@T--version  output version information and exit~%~%~
             ~4@TNOTE: your shell may have its own version of ~a, which ~
             usually supersedes~%~
             ~4@Tthe version described here.  Please refer to your shell's ~
             documentation~%~
             ~4@Tfor details about the options it supports.~%"
            name name description name)
    (format stream "~%~?" *help-header* (list name))))

(defparameter *version* "0.1.0")

(defun print-version (mode &optional (stream *standard-output*))
  "Print version line for MODE."
  (format stream "~a (CL consutils) ~a~%~a
Original coreutils version written by Jim Meyering.
" (mode-program-name mode) *version* *copyright-header*))

(defun %emit (mode stream error-stream print-fn)
  "Run PRINT-FN with (MODE STREAM), flush, and return MODE's exit status.
   On write failure — mirroring atexit(close_stdout) — return 1 for BOTH
   modes."
  (declare (type function print-fn))
  (handler-case
      (progn
        (funcall print-fn mode stream)
        (finish-output stream)
        (mode-exit-status mode))
    (error (e)
      (format error-stream "~a: write error: ~a~%" (mode-program-name mode) e)
      (ignore-errors (finish-output error-stream))
      1)))

(defun run
    (mode args &key (stream *standard-output*) (error-stream *error-output*))
  "Execute the true/false program in MODE with ARGS (the list after argv[0]).
   Returns the exit status without calling SB-EXT:EXIT.

   MODE  — :TRUE or :FALSE.
   ARGS  — command-line arguments as strings."
  (case (classify-args args)
    (:exit    (mode-exit-status mode))
    (:help    (%emit mode stream error-stream #'print-help))
    (:version (%emit mode stream error-stream #'print-version))))

;;; driver.cl ends here
