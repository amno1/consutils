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

(defun read-symlink (path)
  "Read the contents of symbolic link PATH.
   Returns (VALUES TARGET NIL) on success, or (VALUES NIL ERRNO) on failure."
  (with-cstrings (path)
    (if (zerop (length path))
        (values nil sb-posix:enoent)
        (readlink-string path :decode #'system-string))))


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

;; Where the resolution of one path stands.
(defstruct (walk (:copier nil) (:constructor make-walk (mode)))
  (mode :missing :type keyword)
  (done "" :type simple-string)         ; resolved so far, "" for the root
  (pending nil :type list)              ; components still to resolve
  (trailing-slash-p nil :type boolean)
  (links 0 :type fixnum)                ; symbolic links followed
  (seen nil :type (or null hash-table)))

(declaim (inline %keep))
(defun %keep (walk path)
  "Take PATH, one component longer than before, as resolved by WALK."
  (declare (type walk walk)
           (type simple-string path))
  (setf (walk-done walk) path)
  nil)

(defun %parent (path)
  "Return PATH without its last component; \"\" stands for the root."
  (declare (type simple-string path))
  ;; The position is of a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (subseq path 0 (or (position #\/ path :from-end t) 0)))

(defun %loopp (walk component)
  "Note that WALK meets the link COMPONENT; return true if it goes in circles."
  (declare (type walk walk))
  ;; The table keys are device/inode pairs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (incf (walk-links walk))
  (let* ((parent (handler-case
                     (sb-posix:stat (if (string= (walk-done walk) "")
                                        "/"
                                        (walk-done walk)))
                   (sb-posix:syscall-error () nil)))
         (key (and parent
                   (cons (cons (sb-posix:stat-dev parent)
                               (sb-posix:stat-ino parent))
                         (cons component (walk-pending walk)))))
         (table (or (walk-seen walk)
                    (setf (walk-seen walk) (make-hash-table :test #'equal))))
         (seen (or (> (walk-links walk) 40)
                   (and key (gethash key table)))))
    (when key
      (setf (gethash key table) t))
    seen))

(defun %follow-link (walk component candidate target)
  "Replace the link COMPONENT of WALK, which is CANDIDATE, by TARGET; return an
errno or NIL."
  (declare (type walk walk)
           (type simple-string candidate target))
  (let ((last-p (null (walk-pending walk)))
        (length (length target)))
    (cond
      ((%loopp walk component)
       (if (eq (walk-mode walk) :missing)
           (%keep walk candidate)
           sb-posix:eloop))
      ;; No file system should give a link to nothing.
      ((zerop length) sb-posix:enoent)
      (t
       (when (and last-p (char= (char target (1- length)) #\/))
         (setf (walk-trailing-slash-p walk) t))
       (when (char= (char target 0) #\/)
         (setf (walk-done walk) ""))
       (setf (walk-pending walk)
             (append (split-path target) (walk-pending walk)))
       nil))))

(defun %step-existing (walk candidate)
  "Take CANDIDATE, which is no link; return an errno or NIL."
  (declare (type walk walk)
           (type simple-string candidate))
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((st (handler-case (sb-posix:lstat candidate)
              (sb-posix:syscall-error (e)
                (sb-posix:syscall-errno e))))
        (missing-p (eq (walk-mode walk) :missing)))
    (cond
      ((numberp st) (if missing-p (%keep walk candidate) st))
      ((and (not (sb-posix:s-isdir (sb-posix:stat-mode st)))
            (not missing-p)
            (or (walk-pending walk) (walk-trailing-slash-p walk)))
       sb-posix:enotdir)
      (t (%keep walk candidate)))))

(defun %step-failed (walk candidate errno)
  "Take CANDIDATE, which could not be read for ERRNO; return an errno or NIL."
  (declare (type walk walk)
           (type simple-string candidate)
           (type errno errno))
  ;; With -m no failure matters.
  (if (or (eq (walk-mode walk) :missing)
          (and (= errno sb-posix:enoent)
               (eq (walk-mode walk) :all-but-last)
               (null (walk-pending walk))))
      (%keep walk candidate)
      errno))

(defun %step (walk component)
  "Resolve COMPONENT, the next one of WALK; return an errno or NIL."
  (declare (type walk walk)
           (type simple-string component))
  ;; sb-posix wrappers return boxed values.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((string= component ".") nil)
    ((string= component "..")
     (setf (walk-done walk) (%parent (walk-done walk)))
     nil)
    (t
     (let ((candidate (concatenate 'string (walk-done walk) "/" component)))
       (multiple-value-bind (target errno)
           (readlink-string candidate :decode #'system-string)
         (cond
           (target (%follow-link walk component candidate target))
           ((= errno sb-posix:einval) (%step-existing walk candidate))
           (t (%step-failed walk candidate errno))))))))

(defun %working-directory ()
  "Return the working directory, \"\" for the root, or NIL and the errno."
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (let ((cwd (sb-posix:getcwd)))
        (values (if (string= cwd "/") "" (coerce cwd 'simple-string)) nil))
    (sb-posix:syscall-error (e)
      (values nil (sb-posix:syscall-errno e)))))

(defun canonicalize-path (path can-mode)
  "Canonicalize PATH according to CAN-MODE (+CAN-ALL-BUT-LAST+, +CAN-EXISTING+,
   or +CAN-MISSING+). Returns (VALUES CANONICAL-PATH NIL) on success, or
   (VALUES NIL ERRNO) on failure."
  ;; sb-posix wrappers; the errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (path)
    (when (zerop (length path))
      (return-from canonicalize-path (values nil sb-posix:enoent)))
    (let ((walk (make-walk can-mode)))
      (unless (char= (char path 0) #\/)
        (multiple-value-bind (cwd errno) (%working-directory)
          (unless cwd
            (return-from canonicalize-path (values nil errno)))
          (setf (walk-done walk) cwd)))
      (setf (walk-pending walk) (split-path path)
            (walk-trailing-slash-p walk)
            (char= (char path (1- (length path))) #\/))
      (loop while (walk-pending walk)
            do (let ((errno (%step walk (pop (walk-pending walk)))))
                 (when errno
                   (return-from canonicalize-path (values nil errno)))))
      (values (if (string= (walk-done walk) "") "/" (walk-done walk)) nil))))

;;; api.cl ends here
