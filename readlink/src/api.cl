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

;;; Symlink resolution and path canonicalization (-f, -e, -m) matching GNU
;;; readlink.

;;; Code:

(in-package :readlink.api)

(deftype canonicalize-mode () '(member :existing :all-but-last :missing))

(defconstant +can-existing+ :existing
  "Canonicalize mode -e: all components must exist.")

(defconstant +can-all-but-last+ :all-but-last
  "Canonicalize mode -f: all components except possibly the last must exist.")

(defconstant +can-missing+ :missing
  "Canonicalize mode -m: no requirements on component existence.")

(defconstant +loop-threshold+ 20)

(sb-alien:define-alien-type %byte-c-string
  (sb-alien:c-string :external-format :latin-1))

(sb-alien:define-alien-routine ("readlink" %c-readlink) sb-alien:long
  (path %byte-c-string)
  (buf sb-sys:system-area-pointer)
  (bufsiz sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("stat" %c-stat) sb-alien:int
  (path %byte-c-string)
  (buf sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("lstat" %c-lstat) sb-alien:int
  (path %byte-c-string)
  (buf sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("getcwd" %c-getcwd)
    sb-sys:system-area-pointer
  (buf sb-sys:system-area-pointer)
  (size sb-alien:unsigned-long))

(defun %encode-system-path (path)
  "Convert PATH to a Latin-1 byte-string matching the active name encoding."
  (let ((s (cstr path)))
    (cond
      ((not (eq (name-external-format) :latin-1))
       (byte-string (system-octets s)))
      ((every (lambda (c) (< (char-code c) 256)) s) s)
      (t (byte-string (to-octets s))))))

(defun %decode-system-path (byte-str)
  "Decode Latin-1 byte-string BYTE-STR into the active name encoding."
  (if (eq (name-external-format) :latin-1)
      byte-str
      (let ((octets (string-bytes byte-str)))
        (handler-case (system-string octets (length octets))
          (sb-int:character-decoding-error () byte-str)))))

(defun %read-symlink-bytes (path)
  "Read symlink target of byte-string PATH as a byte-string, or (VALUES NIL ERRNO)."
  (loop with size = 256
        for buf = (make-array size :element-type '(unsigned-byte 8))
        do (sb-sys:with-pinned-objects (buf)
             (clear-errno)
             (let ((count (%c-readlink path (sb-sys:vector-sap buf) size)))
               (cond ((minusp count) (return (values nil (errno))))
                     ((< count size)
                      (return (values (byte-string buf 0 count) nil))))))
           (setf size (* 2 size))))

(defun read-symlink (path)
  "Read the contents of symbolic link PATH.
   Returns (VALUES TARGET NIL) on success, or (VALUES NIL ERRNO) on failure."
  (let ((raw (%encode-system-path path)))
    (when (zerop (length raw))
      (return-from read-symlink (values nil sb-posix:enoent)))
    (multiple-value-bind (target errno) (%read-symlink-bytes raw)
      (if target
          (values (%decode-system-path target) nil)
          (values nil errno)))))


;;; Canonicalize (-f, -e, -m)

;; The state of resolving one path.
(defstruct (walk (:copier nil) (:constructor make-walk (mode)))
  (mode +can-missing+ :type canonicalize-mode)
  (done "" :type simple-string)         ; resolved so far, "" for the root
  (pending nil :type list)              ; components still to resolve
  (trailing-slash-p nil :type boolean)
  (links 0 :type fixnum)                ; symbolic links followed
  (trail nil :type list)                ; recent (done comp . pending) before threshold
  (seen nil :type (or null hash-table)))

(declaim (inline %keep))
(defun %keep (walk path)
  "Take PATH, one component longer than before, as resolved by WALK."
  (setf (walk-done walk) path)
  nil)

(defun %resolved-path (walk)
  "Return WALK's resolved path, translating \"\" back to \"/\"."
  (let ((done (walk-done walk)))
    (if (string= done "") "/" done)))

(defun %parent (path)
  "Return PATH without its last component; \"\" stands for the root."
  (subseq path 0 (or (position #\/ path :from-end t) 0)))

(defun %stat-dev-ino (path)
  "Return (DEV . INO) for PATH via stat(2), or NIL on failure."
  (sb-alien:with-alien ((buf (array (sb-alien:unsigned 64) 32)))
    (let ((status (sb-alien:alien-sap buf)))
      (clear-errno)
      (when (zerop (%c-stat path status))
        (cons (st-dev status) (st-ino status))))))

(defun %dirp (path)
  "Check via lstat(2) whether PATH is a directory.
   Returns (VALUES DIR-P ERRNO)."
  (sb-alien:with-alien ((buf (array (sb-alien:unsigned 64) 32)))
    (let ((status (sb-alien:alien-sap buf)))
      (clear-errno)
      (if (zerop (%c-lstat path status))
          (values (= (logand (st-mode status) +s-ifmt+) +s-ifdir+) nil)
          (values nil (errno))))))

(defun %migrate-trail (walk)
  "Populate WALK-SEEN hash table from WALK-TRAIL in chronological order."
  (let ((table (make-hash-table :test #'equal))
        (cached-done nil)
        (cached-id nil))
    (dolist (entry (nreverse (walk-trail walk)))
      (destructuring-bind (done component . pending) entry
        (unless (and cached-done (string= done cached-done))
          (setf cached-done done
                cached-id (%stat-dev-ino (if (string= done "") "/" done))))
        (let ((key (cons (or cached-id done) component)))
          (multiple-value-bind (old found-p) (gethash key table)
            (unless (and found-p (tailp old pending))
              (setf (gethash key table) pending))))))
    (setf (walk-trail walk) nil
          (walk-seen walk) table)))

(defun %loopp (walk component)
  "Note that WALK meets the link COMPONENT.
   Returns (VALUES LOOP-P SAVED-PENDING)."
  (incf (walk-links walk))
  (let ((pending (walk-pending walk)))
    (when (and (null (walk-seen walk)) (< (walk-links walk) +loop-threshold+))
      (let* ((done (walk-done walk))
             (entry (find-if (lambda (e)
                               (and (string= (car e) done)
                                    (string= (cadr e) component)))
                             (walk-trail walk))))
        (cond
          ((and entry (tailp (cddr entry) pending))
           (return-from %loopp (values t (cddr entry))))
          (entry
           (setf (cddr entry) pending))
          (t
           (push (list* done component pending) (walk-trail walk)))))
      (return-from %loopp (values nil nil)))
    (unless (walk-seen walk)
      (%migrate-trail walk))
    (let ((key (cons (or (%stat-dev-ino (%resolved-path walk))
                         (walk-done walk))
                     component))
          (table (walk-seen walk)))
      (multiple-value-bind (prev found-p) (gethash key table)
        (if (and found-p (tailp prev pending))
            (values t prev)
            (progn
              (setf (gethash key table) pending)
              (values nil nil)))))))

(defun %follow-link (walk component candidate target)
  "Replace the link COMPONENT of WALK, which is CANDIDATE, by TARGET; return an
errno or NIL."
  (let ((last-p (null (walk-pending walk)))
        (length (length target)))
    (multiple-value-bind (loop-p saved-pending) (%loopp walk component)
      (cond
        (loop-p
         (if (eq (walk-mode walk) +can-missing+)
             (progn
               (setf (walk-pending walk) saved-pending)
               (%keep walk candidate))
             sb-posix:eloop))
        ;; No file system should give a link to nothing.
        ((zerop length) sb-posix:enoent)
        (t
         (when (and last-p (char= (char target (1- length)) #\/))
           (setf (walk-trailing-slash-p walk) t))
         (when (char= (char target 0) #\/)
           (setf (walk-done walk) ""))
         (setf (walk-pending walk)
               (nconc (split-string target #\/) (walk-pending walk)))
         nil)))))

(defun %step-existing (walk candidate)
  "CANDIDATE is not a link.  Take it into WALK, and return an errno or NIL."
  (when (or (eq (walk-mode walk) +can-missing+)
            (and (null (walk-pending walk))
                 (not (walk-trailing-slash-p walk))))
    (return-from %step-existing (%keep walk candidate)))
  (multiple-value-bind (dir-p err) (%dirp candidate)
    (cond
      (err err)
      ((not dir-p) sb-posix:enotdir)
      (t (%keep walk candidate)))))

(defun %step-failed (walk candidate errno)
  "CANDIDATE could not be read because of ERRNO.  Decide what to do with it,
and return an errno or NIL."
  ;; With -m no failure matters.
  (if (or (eq (walk-mode walk) +can-missing+)
          (and (= errno sb-posix:enoent)
               (eq (walk-mode walk) +can-all-but-last+)
               (null (walk-pending walk))))
      (%keep walk candidate)
      errno))

(defun %step (walk component)
  "Resolve COMPONENT, the next one of WALK; return an errno or NIL."
  (cond
    ((string= component ".") nil)
    ((string= component "..")
     (setf (walk-done walk) (%parent (walk-done walk)))
     nil)
    (t
     (let ((candidate (concatenate 'string (walk-done walk) "/" component)))
       (multiple-value-bind (target errno) (%read-symlink-bytes candidate)
         (cond
           (target (%follow-link walk component candidate target))
           ((= errno sb-posix:einval) (%step-existing walk candidate))
           (t (%step-failed walk candidate errno))))))))

(defun %working-directory ()
  "Return the working directory as a byte-string (\"\" for root), or NIL and the errno."
  (loop with size = 256
        with null = (sb-sys:int-sap 0)
        for buf = (make-array size :element-type '(unsigned-byte 8))
        do (sb-sys:with-pinned-objects (buf)
             (clear-errno)
             (let ((res (%c-getcwd (sb-sys:vector-sap buf) size)))
               (unless (sb-sys:sap= res null)
                 (let* ((len (or (position 0 buf) size))
                        (cwd (byte-string buf 0 len)))
                   (return (values (if (string= cwd "/") "" cwd) nil))))
               (let ((err (errno)))
                 (unless (= err sb-posix:erange)
                   (return (values nil err))))))
           (setf size (* 2 size))))

(defun canonicalize-path (path can-mode)
  "Canonicalize PATH according to CAN-MODE (+CAN-ALL-BUT-LAST+, +CAN-EXISTING+,
   or +CAN-MISSING+). Returns (VALUES CANONICAL-PATH NIL) on success, or
   (VALUES NIL ERRNO) on failure."
  (let ((raw (%encode-system-path path)))
    (when (zerop (length raw))
      (return-from canonicalize-path (values nil sb-posix:enoent)))
    (let ((walk (make-walk can-mode)))
      (unless (char= (char raw 0) #\/)
        (multiple-value-bind (cwd errno) (%working-directory)
          (unless cwd
            (return-from canonicalize-path (values nil errno)))
          (setf (walk-done walk) cwd)))
      (setf (walk-pending walk) (split-string raw #\/)
            (walk-trailing-slash-p walk)
            (char= (char raw (1- (length raw))) #\/))
      (loop while (walk-pending walk)
            do (let ((errno (%step walk (pop (walk-pending walk)))))
                 (when errno
                   (return-from canonicalize-path (values nil errno)))))
      (values (%decode-system-path (%resolved-path walk)) nil))))

;;; api.cl ends here
