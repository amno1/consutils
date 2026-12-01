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

;;; Shared field-order constants, labels, and small path helpers.

;;; Code:

(in-package :uname.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Canonical output order. Also doubles as the "all fields" set used by
;;; -a / -A. uname(1)'s C code iterates in exactly this order when it
;;; checks each PRINT_* bit.
(defparameter +all-fields+
  '(:sysname :nodename :release :version :machine
    :processor :hardware-platform :operating-system))

;;; Labels used by -A / --all-labeled (and for any single field under -A).
(defparameter +field-labels+
  '((:sysname         . "Kernel name")
    (:nodename        . "Node name")
    (:release         . "Kernel release")
    (:version         . "Kernel version")
    (:machine         . "Machine")
    (:processor       . "Processor")
    (:hardware-platform . "Hardware platform")
    (:operating-system  . "Operating system")))

(defun field-label (field)
  (or (cdr (assoc field +field-labels+))
      (string-capitalize (symbol-name field))))

;;; common.cl ends here
