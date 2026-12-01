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

;;; Foreign bindings (setlocale, localeconv, snprintf, write), constants,
;;; raw octet I/O helpers, diagnostics, and quoting for seq.

;;; Code:

(in-package :seq.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-failure+ 1)
(defconstant +lc-all+ 6)
(defconstant +seq-fast-step-limit+ 200)

(defvar *invocation-name* "seq"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(defvar *locale-ok* nil
  "T iff setlocale(LC_ALL, \"\") succeeded.")

(declaim (inline %snprintf-dbl))
(sb-alien:define-alien-routine ("snprintf" %snprintf-dbl) sb-alien:int
  (str sb-sys:system-area-pointer)
  (size sb-alien:unsigned-long)
  (format sb-alien:c-string)
  (val sb-alien:double-float))

(defun c-decimal-point ()
  "Return the active LC_NUMERIC decimal point string from localeconv()."
  ;; The locale's decimal point comes back through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (sap-byte-string
       (sb-sys:int-sap (sb-sys:sap-ref-64 (%localeconv) 0)))
      "."))

;;; common.cl ends here
