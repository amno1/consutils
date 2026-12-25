;;; common.cl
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

;;; The output buffer (bytes: arguments and format are bytes, as in C),
;;; exit handling, quoting and diagnostics.  The program ends by
;;; (THROW 'PRINTF-EXIT STATUS), after flushing what was produced.

;;; Code:

(in-package :printf.api)

(defvar *exit-status* 0
  "The status to exit with when no error ends the program early.")
(defvar *posixly-correct* nil)
(defvar *write-failed* nil
  "NIL, or what is known of a write that failed before the end: its errno, or T
where GNU does not say why.")
(defvar *point* nil
  "NIL, or a list of the locale's decimal point once it has been asked for.")

(defparameter +utf8-replacement-format+ '(:utf-8 :replacement #\?))
(defparameter +latin1-replacement-format+ '(:latin-1 :replacement #\?))

(declaim (ftype (function (octets &key (:start fixnum) (:end (or null fixnum)))
                          (values simple-string &optional))
                from-octets))
(defun from-octets (octets &key (start 0) end)
  "Return the bytes of OCTETS from START to END as a diagnostic shows them."
  (sb-ext:octets-to-string
   octets :start start :end end
          :external-format (if (eq (name-external-format) :latin-1)
                               +latin1-replacement-format+
                               +utf8-replacement-format+)))

;;; Diagnostics and exit

(defun flush-printed ()
  "Write what was printed so far, and remember if that fails.  Returns the
errno then."
  (let ((err (flush-output-buffer)))
    (when err
      (setf *write-failed* err))))

(defun report (control &rest args)
  "Complain, after what was printed before."
  ;; GNU's error() flushes, and the reason for a failure is gone by the end.
  (when (flush-printed)
    (setf *write-failed* t))
  (apply #'diag control args))

(declaim (ftype (function (string &rest t) nil) die))

(defun die (control &rest args)
  "error (EXIT_FAILURE, 0, ...): what was produced so far is written first."
  (apply #'report control args)
  (throw 'printf-exit +exit-failure+))

(defun note-failure ()
  (setf *exit-status* +exit-failure+))

;;; common.cl ends here
