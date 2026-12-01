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

;;; Quoting styles (gnulib quotearg compatibility), symlink resolution,
;;; and path canonicalization (-f, -e, -m) matching GNU readlink.

;;; Code:

(in-package :readlink.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +can-existing+ :existing
  "Canonicalize mode -e: all components must exist.")

(defconstant +can-all-but-last+ :all-but-last
  "Canonicalize mode -f: all components except possibly the last must exist.")

(defconstant +can-missing+ :missing
  "Canonicalize mode -m: no requirements on component existence.")

(defun %link-target (path &optional (size 256))
  "Return the target of the link PATH, or its errno.  SIZE is the first guess
at its length."
  (declare (type string path)
           (type (integer 1 #.(ash 1 30)) size))
  ;; The result is a string or a boxed errno.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((buf (make-array size :element-type '(unsigned-byte 8)))
         (count (sb-sys:with-pinned-objects (buf)
                  (%readlink path (sb-sys:vector-sap buf) size))))
    (cond ((minusp count) (sb-alien:get-errno))
          ((< count size) (system-string buf count))
          (t (%link-target path (* 2 size))))))

(defun read-symlink (path)
  "Read the contents of symbolic link PATH.
   Returns (VALUES TARGET NIL) on success, or (VALUES NIL ERRNO) on failure."
  (with-cstrings (path)
    (if (zerop (length path))
        (values nil sb-posix:enoent)
        (let ((target (%link-target path)))
          (if (stringp target)
              (values target nil)
              (values nil target))))))


;;; Canonicalize (-f, -e, -m)

(defun split-path (string)
  "Split STRING by #\\/, omitting empty components."
  (with-cstrings (string)
    (let ((result nil)
          (len (length string))
          (start 0))
      (loop while (< start len)
            do (loop while (and (< start len) (char= (char string start) #\/))
                     do (incf start))
               (if (< start len)
                   (let ((end (position #\/ string :start start)))
                     (if end
                         (progn
                           (push (subseq string start end) result)
                           (setf start end))
                         (progn
                           (push (subseq string start) result)
                           (setf start len))))))
      (nreverse result))))

(defun join-path (components)
  "Build an absolute path string from a list of directory components."
  (if (null components)
      "/"
      (with-output-to-string (out)
        (dolist (c components)
          (write-char #\/ out)
          (write-string c out)))))

;; Where the resolution of one path stands.
(defstruct (walk (:copier nil) (:constructor make-walk (mode)))
  (mode :missing :type keyword)
  (done nil :type list)                 ; components resolved so far
  (pending nil :type list)              ; components still to resolve
  (trailing-slash-p nil :type boolean)
  (links 0 :type fixnum)                ; symbolic links followed
  (seen (make-hash-table :test #'equal) :type hash-table))

(declaim (inline %keep-component))
(defun %keep-component (walk component)
  "Add COMPONENT to the resolved part of WALK."
  (declare (type walk walk))
  (setf (walk-done walk) (append (walk-done walk) (list component)))
  nil)

(defun %loopp (walk component)
  "Note that WALK meets the link COMPONENT; return true if it goes in circles."
  (declare (type walk walk))
  ;; The table keys are device/inode pairs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (incf (walk-links walk))
  (let* ((parent (handler-case (sb-posix:stat (join-path (walk-done walk)))
                   (error () nil)))
         (key (and parent
                   (cons (cons (sb-posix:stat-dev parent)
                               (sb-posix:stat-ino parent))
                         (cons component (walk-pending walk)))))
         (seen (or (> (walk-links walk) 40)
                   (and key (gethash key (walk-seen walk))))))
    (when key
      (setf (gethash key (walk-seen walk)) t))
    seen))

(defun %follow-link (walk component target)
  "Replace the link COMPONENT of WALK by TARGET; return an errno or NIL."
  (declare (type walk walk)
           (type simple-string target))
  (let ((last-p (null (walk-pending walk))))
    (cond
      ((%loopp walk component)
       (if (eq (walk-mode walk) :missing)
           (%keep-component walk component)
           sb-posix:eloop))
      (t
       (when (and last-p
                  (plusp (length target))
                  (char= (char target (1- (length target))) #\/))
         (setf (walk-trailing-slash-p walk) t))
       (let ((components (split-path target)))
         (when (char= (char target 0) #\/)
           (setf (walk-done walk) nil))
         (setf (walk-pending walk) (append components (walk-pending walk))))
       nil))))

(defun %step-existing (walk component candidate)
  "Take COMPONENT, which is CANDIDATE and no link; return an errno or NIL."
  (declare (type walk walk))
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((st (handler-case (sb-posix:stat candidate)
              (sb-posix:syscall-error (e)
                (sb-posix:syscall-errno e)))))
    (cond
      ((numberp st) st)
      ((and (not (sb-posix:s-isdir (sb-posix:stat-mode st)))
            (not (eq (walk-mode walk) :missing))
            (or (walk-pending walk) (walk-trailing-slash-p walk)))
       sb-posix:enotdir)
      (t (%keep-component walk component)))))

(defun %step-missing (walk component)
  "Take COMPONENT, which does not exist; return an errno or NIL."
  (declare (type walk walk))
  (if (or (eq (walk-mode walk) :missing)
          (and (eq (walk-mode walk) :all-but-last)
               (null (walk-pending walk))))
      (%keep-component walk component)
      sb-posix:enoent))

(defun %step (walk component)
  "Resolve COMPONENT, the next one of WALK; return an errno or NIL."
  (declare (type walk walk)
           (type string component))
  ;; sb-posix wrappers return boxed values.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((string= component ".") nil)
    ((string= component "..")
     (when (walk-done walk)
       (setf (walk-done walk) (butlast (walk-done walk))))
     nil)
    (t
     (let* ((candidate (join-path (append (walk-done walk) (list component))))
            (target (%link-target candidate)))
       (cond
         ((stringp target) (%follow-link walk component target))
         ((= target sb-posix:einval)
          (%step-existing walk component candidate))
         ((= target sb-posix:enoent) (%step-missing walk component))
         (t target))))))

(defun %working-components ()
  "Return the components of the working directory, or :UNKNOWN."
  (let ((cwd (handler-case (sb-posix:getcwd)
               (error () nil))))
    (if cwd (split-path cwd) :unknown)))

(defun canonicalize-path (path can-mode)
  "Canonicalize PATH according to CAN-MODE (+CAN-ALL-BUT-LAST+, +CAN-EXISTING+,
   or +CAN-MISSING+). Returns (VALUES CANONICAL-PATH NIL) on success, or
   (VALUES NIL ERRNO) on failure."
  ;; sb-posix wrappers; the errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (path)
    (when (zerop (length path))
      (return-from canonicalize-path (values nil sb-posix:enoent)))
    (let ((walk (make-walk can-mode))
          (start (if (char= (char path 0) #\/) nil (%working-components))))
      (when (eq start :unknown)
        (return-from canonicalize-path (values nil sb-posix:enoent)))
      (setf (walk-done walk) start
            (walk-pending walk) (split-path path)
            (walk-trailing-slash-p walk)
            (char= (char path (1- (length path))) #\/))
      (loop while (walk-pending walk)
            do (let ((errno (%step walk (pop (walk-pending walk)))))
                 (when errno
                   (return-from canonicalize-path (values nil errno)))))
      (values (join-path (walk-done walk)) nil))))

;;; api.cl ends here
