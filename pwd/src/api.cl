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

(declaim (optimize (speed 3) (safety 1)))


(declaim (inline same-inode-p))
(defun same-inode-p (st1 st2)
  "Return T iff ST1 and ST2 refer to the same device+inode."
  ;; Device and inode numbers are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (= (sb-posix:stat-dev st1) (sb-posix:stat-dev st2))
       (= (sb-posix:stat-ino st1) (sb-posix:stat-ino st2))))

;;; Logical validation

(defun valid-logical-path-p (path)
  "Return T iff PATH has no standalone \".\" or \"..\" component.
   Mirrors pwd.c's textual scan (the `strstr(p, \"/.\")' loop)."
  (with-cstrings (path)
    (let ((pos 0)
          (n (length path)))
      (loop
        (let ((dot-pos (search "/." path :start2 pos)))
          (unless dot-pos (return t))
          (let ((next (+ dot-pos 2)))
            (when (or (>= next n)                              ; "/." at end
                      (char= (char path next) #\/)             ; "/./"
                      (and (char= (char path next) #\.)        ; "/.."
                           (or (>= (1+ next) n)
                               (char= (char path (1+ next)) #\/))))
              (return nil)))
          (setf pos (1+ dot-pos)))))))

(defun logical-getcwd ()
  "Return $PWD if it is an absolute path, free of \".\" / \"..\" components,
   and refers to the same device+inode as \".\". Otherwise NIL. Never chdir's."
  (let ((pwd (sb-ext:posix-getenv "PWD")))
    (when (and pwd
               (plusp (length pwd))
               (char= (char pwd 0) #\/)
               (valid-logical-path-p pwd))
      (handler-case
          (let ((st1 (sb-posix:stat pwd))
                (st2 (sb-posix:stat ".")))
            (when (same-inode-p st1 st2) pwd))
        (error () nil)))))

;;; Robust walk (fallback when getcwd(2) fails)

;; Open a directory only to come back to it.
(defconstant +o-path+ #+linux #x200000 #-linux 0)

(defun %parent-path (height)
  "Return the name of the directory HEIGHT levels up: \"..\", \"../..\", ..."
  (declare (type (integer 1 100000) height))
  (with-output-to-string (out)
    (write-string ".." out)
    (loop repeat (1- height)
          do (write-string "/.." out))))

(defmacro %or-fail ((control &rest args) &body body)
  "Run BODY; if a system call fails there, signal an error saying CONTROL,
formatted with ARGS, and the system's reason."
  `(handler-case (progn ,@body)
     (sb-posix:syscall-error (e)
       (error "~a: ~a" (format nil ,control ,@args)
              (strerror (sb-posix:syscall-errno e))))))

(defun %matching-name (entry dot-sb use-lstat)
  "Return the name of ENTRY if it is the directory of status DOT-SB.

USE-LSTAT says that the inode numbers of the entries cannot be trusted, as
the parent is on another device."
  ;; SB-POSIX returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (cstr (sb-posix:dirent-name entry)))
        (inode (sb-posix:dirent-ino entry)))
    (unless (or (string= name ".") (string= name ".."))
      (if (or use-lstat (zerop inode))
          (let ((status (handler-case (sb-posix:lstat name)
                          (sb-posix:syscall-error () nil))))
            (and status
                 (= (sb-posix:stat-ino status) (sb-posix:stat-ino dot-sb))
                 (or (not use-lstat)
                     (= (sb-posix:stat-dev status)
                        (sb-posix:stat-dev dot-sb)))
                 name))
          (and (= inode (sb-posix:stat-ino dot-sb))
               name)))))

(defun %search-directory (dir dot-sb use-lstat)
  "Return the name in DIR of the directory of status DOT-SB, or NIL."
  ;; The directory and its entries are alien pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; READDIR signals a failure and returns a null pointer at the end.
  (loop for entry = (sb-posix:readdir dir)
        until (sb-alien:null-alien entry)
        thereis (%matching-name entry dot-sb use-lstat)))

(defun find-dir-entry (dot-sb height)
  "Find the name of the current directory within its parent, and change to the
parent. DOT-SB is the status of the current directory; HEIGHT is the level
above where the walk began, for diagnostics.

Returns (VALUES NAME PARENT-STATUS)."
  ;; SB-POSIX returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dir (%or-fail ("cannot open directory ~a"
                        (quote-arg (%parent-path height)))
               (sb-posix:opendir ".."))))
    (unwind-protect
         (progn
           (%or-fail ("failed to chdir to ~a"
                      (quote-arg (%parent-path height)))
             (sb-posix:chdir ".."))
           (let* ((parent (%or-fail ("failed to stat ~a"
                                     (quote-arg (%parent-path height)))
                            (sb-posix:stat ".")))
                  (name (%or-fail ("reading directory ~a"
                                   (quote-arg (%parent-path height)))
                          (%search-directory
                           dir dot-sb
                           (/= (sb-posix:stat-dev parent)
                               (sb-posix:stat-dev dot-sb))))))
             (unless name
               (error "couldn't find directory entry in ~a with matching ~
                       i-node" (quote-arg (%parent-path height))))
             (values name parent)))
      (sb-posix:closedir dir))))

(defun %walk-to-root ()
  "Return the name of the current directory, leaving it at \"/\"."
  ;; SB-POSIX returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dot-sb (%or-fail ("failed to stat ~a" (quoteaf-arg "."))
                  (sb-posix:stat ".")))
        (root (%or-fail ("failed to get attributes of ~a" (quoteaf-arg "/"))
                (sb-posix:stat "/")))
        (names nil))
    (loop for height of-type fixnum from 1
          until (same-inode-p dot-sb root)
          do (multiple-value-bind (name parent) (find-dir-entry dot-sb height)
               (push name names)
               (setf dot-sb parent)))
    (if names
        (format nil "~{/~a~}" names)
        "/")))

(defun robust-getcwd ()
  "Return the absolute path of \".\" by walking up to \"/\" matching inodes.
The working directory is the same afterwards. Use only when getcwd(2) fails."
  (let ((origin (sb-posix:open "." +o-path+)))
    (unwind-protect (%walk-to-root)
      (sb-posix:fchdir origin)
      (sb-posix:close origin))))


;;; Physical

(defun physical-getcwd ()
  "Return the physical working directory. Tries getcwd(2) first; on failure
   walks up via ROBUST-GETCWD."
  (handler-case
      (sb-posix:getcwd)
    (error ()
      (robust-getcwd))))


;;; Combined

(defun current-directory (&key (logical nil))
  "Return the current directory as a string.
   When LOGICAL is true, prefer a validated $PWD; otherwise (or on
   validation failure) fall back to PHYSICAL-GETCWD."
  (if logical
      (or (logical-getcwd) (physical-getcwd))
      (physical-getcwd)))

;;; api.cl ends here
