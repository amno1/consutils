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

(defun %safe-dirent-ino (entry)
  "Return the inode from ENTRY, or 0 if the platform doesn't populate d_ino."
  (handler-case
      (the (integer 0 #.most-positive-fixnum) (sb-posix:dirent-ino entry))
    (error () 0)))

(defun find-dir-entry (dot-sb height)
  "Find the basename of the current directory within its parent and chdir
   to the parent. DOT-SB is the stat of the current directory; HEIGHT is
   the level above the original cwd (1 = immediate parent) used only for
   diagnostics.

   Returns (VALUES BASENAME PARENT-STAT).

   Mirrors pwd.c's find_dir_entry, including the cross-device `lstat`
   fallback: when the child and parent live on different devices, `d_ino`
   can't be trusted and every entry is stat'd and its `st_dev` verified."
  ;; SB-POSIX:READDIR and friends take the DIR pointer as a boxed object.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((parent-path (make-parent-path height))
         (dir (handler-case (sb-posix:opendir "..")
                (error (e)
                  (error "cannot open directory ~s: ~a" parent-path e)))))
    (unwind-protect
         (progn
           (handler-case (sb-posix:chdir "..")
             (error (e)
               (error "failed to chdir to ~s: ~a" parent-path e)))
           (let* ((parent-sb (handler-case (sb-posix:stat ".")
                               (error (e)
                                 (error "failed to stat ~s: ~a" parent-path
                                        e))))
                  (use-lstat (not (= (st-dev parent-sb)
                                     (st-dev dot-sb))))
                  (found nil))
             (loop for entry = (sb-posix:readdir dir)
                   while entry
                   do (let ((name (cstr (sb-posix:dirent-name entry))))
                        (unless (or (string= name ".")
                                    (string= name ".."))
                          (let* ((raw-ino (%safe-dirent-ino entry))
                                 (need-lstat (or (zerop raw-ino) use-lstat))
                                 (ent-sb (when need-lstat
                                           (handler-case (sb-posix:lstat name)
                                             (error () nil))))
                                 (ino (cond (ent-sb           (st-ino ent-sb))
                                            ((plusp raw-ino)  raw-ino)
                                            (t                nil))))
                            (when (and ino
                                       (= ino (st-ino dot-sb))
                                       (or (not use-lstat)
                                           (and ent-sb
                                                (= (st-dev ent-sb)
                                                   (st-dev dot-sb)))))
                              (setf found t)
                              (return-from find-dir-entry
                                (values name parent-sb)))))))
             (unless found
               (error "couldn't find directory entry in ~s with matching i-node"
                      parent-path)))))
      (handler-case (sb-posix:closedir dir) (error () nil))))

(defun robust-getcwd ()
  "Return the absolute path of \".\" by walking up to \"/\" matching inodes.
   Chdir's to \"/\" as a side effect (mirrors pwd.c's main). Use only as a
   fallback when getcwd(2) has failed."
  (let ((names nil)
        (dot-sb (handler-case (sb-posix:stat ".")
                  (error (e)
                    (error "failed to stat \".\": ~a" e))))
        (root (handler-case (root-stat)
                (error (e)
                  (error "failed to get attributes of \"/\": ~a" e))))
        (height 1))
    (declare (type fixnum height))
    (loop
      (when (same-inode-p dot-sb root)
        (return))
      (multiple-value-bind (name parent-sb) (find-dir-entry dot-sb height)
        (push name names)
        (setf dot-sb parent-sb))
      (incf height))
    (if (null names)
        "/"
        (with-output-to-string (out)
          (dolist (n names) (write-char #\/ out) (write-string n out))))))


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
