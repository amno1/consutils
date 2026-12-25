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

;;; The three parts of pwd's algorithm — pure except for the OS calls
;;; needed to verify inode identity and walk up the tree:
;;;
;;;   LOGICAL-GETCWD  — validate $PWD textually then with stat.
;;;   PHYSICAL-GETCWD — getcwd(2), then fall back to ROBUST-GETCWD.
;;;   ROBUST-GETCWD   — walk up from "." to "/" matching inodes.
;;;
;;; CURRENT-DIRECTORY combines the two for the common -L / -P decision.

;;; Code:

(in-package :pwd.api)

(defconstant +o-path+ #+linux #x200000 #-linux 0)
(defconstant +dirent-name-offset+ 19)

(sb-alien:define-alien-type %byte-c-string
  (sb-alien:c-string :external-format :latin-1))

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

(sb-alien:define-alien-routine ("getenv" %c-getenv) %byte-c-string
  (name %byte-c-string))

(sb-alien:define-alien-routine ("open" %c-open) sb-alien:int
  (path %byte-c-string)
  (flags sb-alien:int)
  (mode sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("opendir" %c-opendir)
    sb-sys:system-area-pointer
  (name %byte-c-string))

(sb-alien:define-alien-routine ("chdir" %c-chdir) sb-alien:int
  (path %byte-c-string))

(sb-alien:define-alien-routine ("fchdir" %c-fchdir) sb-alien:int
  (fd sb-alien:int))

(defun %decode-system-path (byte-str)
  "Decode Latin-1 byte-string BYTE-STR into the active name encoding."
  (if (eq (name-external-format) :latin-1)
      byte-str
      (let ((octets (string-bytes byte-str)))
        (handler-case (system-string octets (length octets))
          (sb-int:character-decoding-error () byte-str)))))

(defun %null-sap-p (sap)
  "Return true if SAP is a null pointer."
  (declare (type sb-sys:system-area-pointer sap))
  (sb-sys:sap= sap (sb-sys:int-sap 0)))

(defun %stat-dev-ino (path &optional follow-p)
  "Return (VALUES (DEV . INO) NIL) for PATH, or (VALUES NIL ERRNO) on failure."
  (sb-alien:with-alien ((buf (array (sb-alien:unsigned 64) 32)))
    (let ((status (sb-alien:alien-sap buf)))
      (clear-errno)
      (if (zerop (if follow-p
                     (%c-stat path status)
                     (%c-lstat path status)))
          (values (cons (st-dev status) (st-ino status)) nil)
          (values nil (errno))))))

(declaim (inline %same-inode-p))
(defun %same-inode-p (id1 id2)
  "Return T iff ID1 and ID2 refer to the same device+inode."
  (and (= (car id1) (car id2))
       (= (cdr id1) (cdr id2))))


;;; Logical validation

(defun %dot-component-p (path after-dot n)
  "AFTER-DOT is the position after a #\. in PATH.  Return true if that dot ends
a \".\" or \"..\" component."
  (or (>= after-dot n)
      (char= (char path after-dot) #\/)
      (and (char= (char path after-dot) #\.)
           (or (>= (1+ after-dot) n)
               (char= (char path (1+ after-dot)) #\/)))))

(defun valid-logical-path-p (path)
  "Return T iff PATH has no standalone \".\" or \"..\" component.
   Mirrors pwd.c's textual scan (the `strstr(p, \"/.\")' loop)."
  (with-cstrings (path)
    (let ((n (length path)))
      (when (and (plusp n)
                 (char= (char path 0) #\.)
                 (%dot-component-p path 1 n))
        (return-from valid-logical-path-p nil))
      (loop with pos = 0
            for dot-pos = (search "/." path :start2 pos)
            while dot-pos
            when (%dot-component-p path (+ dot-pos 2) n)
              do (return-from valid-logical-path-p nil)
            do (setf pos (+ dot-pos 2))
            finally (return t)))))

(defun logical-getcwd ()
  "Return $PWD if it is an absolute path, free of \".\" / \"..\" components,
   and refers to the same device+inode as \".\". Otherwise NIL. Never chdir's."
  (let ((pwd (%c-getenv "PWD")))
    (when (and pwd
               (plusp (length pwd))
               (char= (char pwd 0) #\/)
               (valid-logical-path-p pwd))
      (let ((id1 (%stat-dev-ino pwd t))
            (id2 (%stat-dev-ino "." t)))
        (when (and id1 id2 (%same-inode-p id1 id2))
          (%decode-system-path pwd))))))

;;; Robust walk (fallback when getcwd(2) fails)

(defun %parent-path (height)
  "Return the name of the directory HEIGHT levels up: \"..\", \"../..\", ..."
  (declare (type (integer 1 *) height))
  (with-output-to-string (out)
    (write-string ".." out)
    (loop repeat (1- height)
          do (write-string "/.." out))))

(defun %syscall-fail (err control &rest args)
  "Signal a formatted error combining CONTROL/ARGS and strerror(ERR)."
  (error "~a: ~a" (apply #'format nil control args) (strerror err)))

(defun %matching-name (entry dot-id use-lstat)
  "Return the raw byte-string name of ENTRY if it matches DOT-ID.

USE-LSTAT says that the inode numbers of the entries cannot be trusted, as
the parent is on another device."
  (let ((name (sap-byte-string (sb-sys:sap+ entry +dirent-name-offset+)))
        (inode (sb-sys:sap-ref-64 entry 0)))
    (unless (or (string= name ".") (string= name ".."))
      (if (or use-lstat (zerop inode))
          (let ((status (%stat-dev-ino name nil)))
            (and status
                 (= (cdr status) (cdr dot-id))
                 (or (not use-lstat)
                     (= (car status) (car dot-id)))
                 name))
          (and (= inode (cdr dot-id))
               name)))))

(defun %search-directory (dir dot-id use-lstat)
  "Return (VALUES NAME ERRNO) for the entry in DIR matching DOT-ID."
  (loop
    (clear-errno)
    (let ((entry (%readdir dir)))
      (when (%null-sap-p entry)
        (let ((err (errno)))
          (return (values nil (unless (zerop err) err)))))
      (let ((match (%matching-name entry dot-id use-lstat)))
        (when match
          (return (values match nil)))))))

(defun find-dir-entry (dot-id height)
  "Find the name of the current directory within its parent, and change to the
parent. DOT-ID is (DEV . INO) of the current directory; HEIGHT is the level
above where the walk began, for diagnostics.

Returns (VALUES NAME PARENT-ID)."
  (let ((parent-q nil))
    (flet ((parent-label ()
             (or parent-q (setf parent-q (quote-arg (%parent-path height))))))
      (clear-errno)
      (let ((dir (%c-opendir "..")))
        (when (%null-sap-p dir)
          (%syscall-fail (errno) "cannot open directory ~a" (parent-label)))
        (unwind-protect
             (progn
               (clear-errno)
               (when (minusp (%c-chdir ".."))
                 (%syscall-fail (errno) "failed to chdir to ~a"
                                (parent-label)))
               (multiple-value-bind (parent-id err) (%stat-dev-ino "." t)
                 (unless parent-id
                   (%syscall-fail err "failed to stat ~a" (parent-label)))
                 (multiple-value-bind (name search-err)
                     (%search-directory dir dot-id
                                        (/= (car parent-id) (car dot-id)))
                   (when search-err
                     (%syscall-fail search-err "reading directory ~a"
                                    (parent-label)))
                   (unless name
                     (error
                      "couldn't find directory entry in ~a with matching ~
                             i-node" (parent-label)))
                   (values name parent-id))))
          (%closedir dir))))))

(defun %walk-to-root ()
  "Return the raw byte-string path of the current directory, leaving cwd at
\"/\"."
  (multiple-value-bind (dot-id err) (%stat-dev-ino "." t)
    (unless dot-id
      (%syscall-fail err "failed to stat ~a" (quoteaf-arg ".")))
    (multiple-value-bind (root-id root-err) (%stat-dev-ino "/" t)
      (unless root-id
        (%syscall-fail root-err "failed to get attributes of ~a"
                       (quoteaf-arg "/")))
      (let ((names nil))
        (loop for height from 1
              until (%same-inode-p dot-id root-id)
              do (multiple-value-bind (name parent)
                     (find-dir-entry dot-id height)
                   (push name names)
                   (setf dot-id parent)))
        (if names
            (format nil "~{/~a~}" names)
            "/")))))

(defun robust-getcwd ()
  "Return the absolute path of \".\" by walking up to \"/\" matching inodes.
The working directory is the same afterwards. Use only when getcwd(2) fails."
  (clear-errno)
  (let ((origin (%c-open "." +o-path+ 0)))
    (when (minusp origin)
      (%syscall-fail (errno) "cannot open ~a" (quoteaf-arg ".")))
    (%decode-system-path
     (unwind-protect (%walk-to-root)
       (unwind-protect (ignore-errors (%c-fchdir origin))
         (ignore-errors (%close origin)))))))


;;; Physical

(defun physical-getcwd ()
  "Return the physical working directory. Tries getcwd(2) first; on failure
   walks up via ROBUST-GETCWD."
  (loop with size = 256
        for buf = (make-array size :element-type '(unsigned-byte 8))
        do (sb-sys:with-pinned-objects (buf)
             (clear-errno)
             (let ((res (%c-getcwd (sb-sys:vector-sap buf) size)))
               (unless (%null-sap-p res)
                 (let ((len (or (position 0 buf) size)))
                   (return (%decode-system-path (byte-string buf 0 len)))))
               (unless (= (errno) sb-posix:erange)
                 (return (robust-getcwd)))))
           (setf size (* 2 size))))


;;; Combined

(defun current-directory (&key (logical nil))
  "Return the current directory as a string.
   When LOGICAL is true, prefer a validated $PWD; otherwise (or on
   validation failure) fall back to PHYSICAL-GETCWD."
  (if logical
      (or (logical-getcwd) (physical-getcwd))
      (physical-getcwd)))

;;; api.cl ends here
