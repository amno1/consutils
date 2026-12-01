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

;;; Foreign bindings, exit statuses, diagnostics, and quote/quoteaf for nohup.

;;; Code:

(in-package :nohup.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)

(defconstant +f-dupfd-cloexec+ 1030)
(defconstant +sighup+ 1)
(defconstant +sig-ign+ 1)

(defvar *invocation-name* "nohup"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(declaim (inline %signal))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("signal" %signal) sb-sys:system-area-pointer
    (signum sb-alien:int)
    (handler sb-alien:unsigned-long)))

;;; common.cl ends here
