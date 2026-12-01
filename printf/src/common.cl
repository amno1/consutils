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

(declaim (optimize (speed 3) (safety 1)))

(defvar *exit-status* 0
  "The status to exit with when no error ends the program early.")
(defvar *posixly-correct* nil)
(defvar *point* nil
  "NIL, or a list of the locale's decimal point once it has been asked for.")


(declaim (ftype (function (octets &key (:start fixnum) (:end (or null fixnum)))
                          (values simple-string &optional))
                from-octets))
(defun from-octets (octets &key (start 0) end)
  "Return the bytes of OCTETS from START to END as a diagnostic shows them."
  ;; The external format is looked up each time.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:octets-to-string
   octets :start start :end end
          :external-format (list (name-external-format)
                                 :replacement #\?)))


;;; Diagnostics and exit

(declaim (ftype (function (string &rest t) nil) die))

(defun die (control &rest args)
  "error (EXIT_FAILURE, 0, ...): what was produced so far is written first."
  (flush-output-buffer)
  (apply #'diag control args)
  (throw 'printf-exit 1))

(defun note-failure ()
  (setf *exit-status* 1))

;;; common.cl ends here
