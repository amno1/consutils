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

(in-package #:tail.driver)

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

(declaim (inline %same-file-p %advance))

(defun %same-file-p (spec info)
  "True if INFO is the status of the file that SPEC has open."
  (declare (type spec spec)
           (type file-status info))
  (and (= (spec-dev spec) (file-status-dev info))
       (= (spec-ino spec) (file-status-ino info))))

(defun %advance (spec count)
  "Move the read position of SPEC past the COUNT bytes that were printed."
  (declare (type spec spec)
           (type index count))
  (setf (spec-read-pos spec)
        (min +largest-count+ (+ (spec-read-pos spec) count))))

(defun %restart-truncated (spec fd)
  "Say that the file of SPEC, open on FD, shrank, and go back to its start."
  (declare (type spec spec)
           (type fixnum fd))
  (diag "~a: file truncated" (quote-name (spec-pretty spec)))
  (setf (spec-read-pos spec)
        (or (seek fd 0 sb-posix:seek-set) 0)))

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
             (not (conslib.filesystems:local-filesystem-p
                   (sb-sys:sap-ref-64 sap 0))))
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


;;; The first pass over a file

(defun %print-tail (spec fd info)
  "Print the last part of FD, the file of SPEC.  Returns true if it could be
read."
  (declare (type spec spec)
           (type fixnum fd)
           (type file-status info))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno)
      (tail-fd fd 1 info (tail-config-count *config*)
               (and (tail-config-lines *config*) (tail-config-delim *config*))
               (tail-config-from-start *config*))
    (case kind
      (:write (%write-failed errno))
      (:read (diag "error reading ~a: ~a" (quoteaf-arg (spec-pretty spec))
                   (strerror errno))
             (setf (spec-errnum spec) errno)
             nil)
      (t (setf (spec-errnum spec) 0)
         t))))

(defun %check-type (spec info ok)
  "Note whether the file of SPEC, with status INFO, can be followed.
OK is whether it could be read, and the value is whether it still counts."
  (declare (type spec spec)
           (type file-status info))
  (cond ((%tailable-type-p (file-status-mode info))
         (setf (spec-tailable spec) t)
         ok)
        ((tail-config-follow *config*)
         (setf (spec-errnum spec) -1)
         (diag "~a: cannot follow end of this type of file~a"
               (quote-name (spec-pretty spec))
               (if (tail-config-retry *config*)
                   ""
                   "; giving up on this name"))
         nil)
        (t ok)))

(defun %print-open-file (spec fd)
  "Print the header and the last part of FD, the file of SPEC.
Returns whether all went well, and the status of the file if there is one."
  (declare (type spec spec)
           (type fixnum fd))
  (when *headers*
    (%write-header (spec-pretty spec)))
  (let ((info (fd-status fd)))
    (cond ((null info)
           (setf (spec-errnum spec) (errno))
           (diag "cannot fstat ~a: ~a" (quoteaf-arg (spec-pretty spec))
                 (strerror (errno)))
           (values nil nil))
          (t
           (values (%check-type spec info (%print-tail spec fd info))
                   info)))))

(defun %keep-open (spec fd info ok stdin)
  "Get SPEC ready to be followed on FD, or give it up unless OK."
  (declare (type spec spec)
           (type fixnum fd))
  (cond (ok
         (%record-open spec fd info (if stdin -1 1))
         (setf (spec-remote spec) (%remotep fd spec)))
        (t
         (setf (spec-ignore spec) (not (tail-config-retry *config*)))
         (%close-spec-fd fd spec)
         (setf (spec-fd spec) -1))))

(defun %open-failed (spec)
  "Report that the file of SPEC cannot be opened."
  (declare (type spec spec))
  (let ((errno (errno)))
    (when (tail-config-follow *config*)
      (setf (spec-fd spec) -1
            (spec-errnum spec) errno
            (spec-ignore spec) (not (tail-config-retry *config*))
            (spec-dev spec) 0
            (spec-ino spec) 0))
    (diag "cannot open ~a for reading: ~a" (quoteaf-arg (spec-pretty spec))
          (strerror errno))))

(defun %stdin-name-p (name)
  "True if the file operand NAME means standard input."
  (declare (type string name))
  (with-cstrings (name)
    (string= name "-")))

(defun %tail-file (spec several)
  "Print the last part of the file of SPEC.  SEVERAL says there are more
files.  Returns true if all went well."
  (declare (type spec spec))
  (let* ((follow (tail-config-follow *config*))
         (stdin (%stdin-name-p (spec-name spec)))
         ;; A read must not block when other things are waited for too.
         (flags (if (and follow
                         (or several
                             (tail-config-pids *config*)))
                    sb-posix:o-nonblock
                    0))
         (fd (if stdin
                 0
                 (%open (spec-name spec) flags 0))))
    (declare (type fixnum fd))
    (setf (spec-tailable spec) nil)
    (if (minusp fd)
        (progn (%open-failed spec) nil)
        (multiple-value-bind (ok info) (%print-open-file spec fd)
          (cond (follow
                 (%keep-open spec fd info ok stdin))
                ((and (not stdin) (minusp (%close fd)))
                 (diag "error reading ~a: ~a"
                       (quoteaf-arg (spec-pretty spec))
                       (strerror (errno)))
                 (setf ok nil)))
          ok))))

;;; files.cl ends here
