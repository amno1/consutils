;;; api.cl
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

;;; Pure system-information API. No stream I/O here — library users can
;;; call GET-SYSTEM-INFO / UNAME-FIELDS and format the result however they
;;; like. The CLI driver lives in uname-driver.cl.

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

(declaim (inline field-label))
(defun field-label (field)
  (or (cdr (assoc field +field-labels+))
      (string-capitalize (symbol-name field))))

(defstruct (system-info (:copier nil))
  (sysname  "" :type string)
  (nodename "" :type string)
  (release  "" :type string)
  (version  "" :type string)
  (machine  "" :type string)
  (processor "unknown" :type string)
  (hardware-platform "unknown" :type string)
  (operating-system "" :type string))

;;; Low-level probes

(defparameter +uname-fields+ '(:sysname :nodename :release :version :machine)
  "The fields that come from uname(2).")

(defun get-uname-raw (fields)
  "Return the strings of those of FIELDS that uname(2) knows, as a plist.
Signals an error if the call fails."
  (declare (type list fields))
  (let ((wanted (remove-if-not (lambda (f) (member f +uname-fields+)) fields)))
    (when wanted
      (multiple-value-bind (strings errno) (utsname-strings wanted)
        (unless strings
          (error "cannot get system name: ~a" (strerror errno)))
        (loop for field in wanted
              for string in strings
              collect field
              collect string)))))

(defun host-operating-system ()
  "Return the HOST_OPERATING_SYSTEM-style name of this OS.
   GNU/Linux on Linux, \"Darwin\" on macOS, etc."
  (let ((type (software-type)))
    (cond
      ((string-equal type "Linux") "GNU/Linux")
      (t (or type "")))))

;;; Public system-info accessor

(defun get-system-info (&optional (fields +all-fields+))
  "Return a SYSTEM-INFO holding FIELDS, from uname(2) and the OS name.  The
other uname(2) fields are left empty.

   On Linux (matching GNU uname), processor and hardware-platform are
   \"unknown\" because none of the ports (sysinfo/SI_ARCHITECTURE,
   sysctl/UNAME_PROCESSOR, sysctl/UNAME_HARDWARE_PLATFORM) are enabled."
  (let ((names (get-uname-raw fields)))
    (make-system-info
     :sysname          (getf names :sysname "")
     :nodename         (getf names :nodename "")
     :release          (getf names :release "")
     :version          (getf names :version "")
     :machine          (getf names :machine "")
     :operating-system (host-operating-system))))

(defun system-field-value (info field)
  "Return the string value of FIELD from INFO."
  (ecase field
    (:sysname           (system-info-sysname info))
    (:nodename          (system-info-nodename info))
    (:release           (system-info-release info))
    (:version           (system-info-version info))
    (:machine           (system-info-machine info))
    (:processor         (system-info-processor info))
    (:hardware-platform (system-info-hardware-platform info))
    (:operating-system  (system-info-operating-system info))))

(defun uname-fields (fields &key all-p (info (get-system-info fields)))
  "Return an ordered alist of (KEYWORD . VALUE) pairs for FIELDS.

   FIELDS is a list of keywords drawn from +ALL-FIELDS+. Ordering follows
   +ALL-FIELDS+ regardless of the order the caller supplied them in.

   When ALL-P is true (the caller supplied -a / -A), an \"unknown\"
   :PROCESSOR or :HARDWARE-PLATFORM value is omitted — this mirrors
   uname.c's `if (toprint == UINT_MAX && element == unknown)' test, which
   is why only -a / -A trigger the omission: no combination of individual
   -s -n -r -v -m -p -i -o options can produce UINT_MAX."
  ;; The field values are strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let (result)
    (dolist (field +all-fields+)
      (when (member field fields :test #'eq)
        (let ((val (system-field-value info field)))
          (unless (and all-p
                       (or (eq field :processor) (eq field :hardware-platform))
                       (string= val "unknown"))
            (push (cons field val) result)))))
    (nreverse result)))

;;; api.cl ends here
