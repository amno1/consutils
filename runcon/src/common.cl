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

;;; Failing as runcon does.

;;; Code:

(in-package :runcon.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %cancel))
(defun %cancel ()
  "Exit with the status runcon uses for its own failures."
  (maybe-exit +exit-canceled+))

(defun %function (name)
  "Return the address of the libselinux function NAME, or exit."
  ;; Addresses are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (selinux-function name)
      (progn
        (diag "~a may be used only on a SELinux kernel" *program-name*)
        (%cancel))))

;;; common.cl ends here
