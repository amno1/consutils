;;; files.cl -- the files tail was given, and printing their ends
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

;;; A SPEC is one file operand.  When following, it keeps the descriptor and
;;; what the file looked like when it was last read.

;;; Code:

(in-package :tail.cli)

(declaim (optimize (speed 3) (safety 1)))

;; The 64-bit slots are boxed when read through their accessors.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (spec (:copier nil)
                 (:predicate nil)
                 (:constructor make-spec (name pretty)))
  "One file operand: NAME as given, \"-\" for standard input, and PRETTY, the
name that is printed."
  (name "" :type string)
  (pretty "" :type string)
  (fd -1 :type fixnum)
  (errnum 0 :type fixnum)         ; 0, an errno, or -1
  (ignore nil :type boolean)
  (remote nil :type boolean)
  (tailable nil :type boolean)
  (blocking -1 :type (integer -1 1))  ; -1 when not known
  (mtime-sec 0 :type fixnum)
  (mtime-nsec 0 :type fixnum)
  (dev 0 :type (unsigned-byte 64))
  (ino 0 :type (unsigned-byte 64))
  (mode 0 :type (unsigned-byte 32))
  (read-pos 0 :type fixnum)
  (unchanged 0 :type fixnum)
  (watch -1 :type fixnum)         ; the inotify watch of the file
  (parent-watch -1 :type fixnum)  ; and of its directory
  (base 0 :type fixnum))          ; where the last part of NAME starts
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(defvar *config* nil "The options of the current run.")
(defvar *headers* nil "True to print a header before each file.")
(defvar *first-header* t "True until a header has been printed.")

(defun %die (control &rest args)
  "Print the diagnostic CONTROL with ARGS and leave with status 1."
  (apply #'diag control args)
  (throw 'tail-exit 1))

(defun %write-failed (errno)
  "Report that standard output cannot be written, and give up."
  (%die "error writing 'standard output': ~a" (strerror errno)))

(defun %write-header (pretty)
  "Print the line that comes before the file called PRETTY."
  (declare (type string pretty))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((failed (write-file-header 1 pretty *first-header*)))
    (setf *first-header* nil)
    (when failed
      (%write-failed failed))))

(defun %close-spec-fd (fd spec)
  "Close FD, a descriptor of the file of SPEC, unless it is standard input."
  (declare (type fixnum fd)
           (type spec spec))
  (when (and (< 0 fd) (minusp (%close fd)))
    (diag "closing ~a (fd=~d): ~a" (quoteaf-arg (spec-pretty spec)) fd
          (strerror (errno)))))

(defun %record-open (spec fd info blocking)
  "Note in SPEC that it is open on FD, with the status INFO.
BLOCKING is 0 or 1 as FD is non-blocking or not, and -1 if not known."
  (declare (type spec spec)
           (type fixnum fd blocking)
           (type file-status info))
  (setf (spec-fd spec) fd
        (spec-mtime-sec spec) (file-status-mtime-sec info)
        (spec-mtime-nsec spec) (file-status-mtime-nsec info)
        (spec-dev spec) (file-status-dev info)
        (spec-ino spec) (file-status-ino info)
        (spec-mode spec) (file-status-mode info)
        (spec-blocking spec) blocking
        (spec-unchanged spec) 0
        (spec-ignore spec) nil)
  (when (mode-type-p (file-status-mode info) +s-ifreg+)
    (let ((position (seek fd 0 sb-posix:seek-cur)))
      (unless position
        (%die "~a: cannot seek to relative offset 0"
              (quote-name (spec-pretty spec))))
      (setf (spec-read-pos spec) position))))

(defun %remotep (fd spec)
  "True unless the file of SPEC, open on FD, is on a local file system."
  (declare (type fixnum fd)
           (type spec spec))
  ;; The type is a raw word in struct statfs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((buffer (array sb-alien:unsigned-char 256)))
    (let ((sap (sb-alien:alien-sap buffer)))
      (cond ((zerop (%fstatfs fd sap))
             (not (local-filesystem-p (sb-sys:sap-ref-64 sap 0))))
            (t
             (unless (= (errno) sb-posix:enosys)
               (diag "cannot determine location of ~a. ~
                      reverting to polling: ~a"
                     (quoteaf-arg (spec-pretty spec)) (strerror (errno))))
             t)))))

(defun %tailable-type-p (mode)
  "True if a file of MODE is of a type tail can follow."
  (declare (type (unsigned-byte 32) mode))
  (or (mode-type-p mode +s-ifreg+)
      (mode-type-p mode +s-ififo+)
      (mode-type-p mode +s-ifsock+)
      (mode-type-p mode +s-ifchr+)))


