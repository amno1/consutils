;;; driver.cl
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

;;; Driver for chroot: validates --skip-chdir, preloads passwd/group lookups
;;; outside chroot, chroot/chdir, resolves user/group/supplementary groups
;;; inside chroot, drops privileges, and execs the command.

;;; Code:

(in-package #:chroot.driver)

(declaim (optimize (speed 3) (safety 1)))

;;; The ids the command is to run with.  Some are looked up before the change
;;; of root, to load the NSS modules and to have something to fall back on.

(defstruct (ids (:copier nil))
  (uid nil :type (or null (unsigned-byte 32)))
  (gid nil :type (or null (unsigned-byte 32)))
  (gid-inferred nil :type boolean)      ; GID came from the passwd entry
  (username nil)
  (outer-gids nil :type list)           ; groups found outside the new root
  (outer-gids-p nil :type boolean))

(defun %lookup-outside (ids userspec groups)
  "Store in IDS what we can find out about USERSPEC and GROUPS before chroot."
  (declare (type (or null cstring) groups))
  ;; sb-posix takes and returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when userspec
    (multiple-value-bind (uid gid err warn) (parse-user-spec userspec)
      (unless (and err (not warn))
        (setf (ids-uid ids) uid
              (ids-gid ids) gid))))
  (when (and (ids-uid ids) (or (null groups) (null (ids-gid ids))))
    (let ((pw (lookup-pwuid (ids-uid ids))))
      (when pw
        (unless (ids-gid ids)
          (setf (ids-gid ids) (user-entry-gid pw)
                (ids-gid-inferred ids) t))
        (setf (ids-username ids) (user-entry-name pw))))))

(defun %lookup-groups-outside (ids groups)
  "Store in IDS the supplementary groups that can be found before chroot."
  (declare (type (or null cstring) groups))
  ;; Group ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and groups (plusp (length groups)))
     (multiple-value-bind (gids ok)
         (parse-additional-groups groups :show-errors nil)
       (when ok
         (setf (ids-outer-gids ids) gids
               (ids-outer-gids-p ids) t))))
    ((and (null groups) (ids-gid ids) (ids-username ids))
     (let ((gids (user-groups (ids-username ids) (ids-gid ids))))
       (unless (eq gids :error)
         (setf (ids-outer-gids ids) gids
               (ids-outer-gids-p ids) t))))))

(defun %enter-root (newroot skip-chdir)
  "Change the root to NEWROOT; diagnose and return false if that fails."
  (and (handler-case (progn (sb-posix:chroot newroot) t)
         (sb-posix:syscall-error (e)
           (diag-errno (sb-posix:syscall-errno e)
                       "cannot change root directory to ~a"
                       (quote-arg newroot))
           nil))
       (or skip-chdir
           (handler-case (progn (sb-posix:chdir "/") t)
             (sb-posix:syscall-error (e)
               (diag-errno (sb-posix:syscall-errno e)
                           "cannot chdir to root directory")
               nil)))))

(defun %parse-spec-inside (ids userspec groups)
  "Look up the ids of USERSPEC in the new root.  Return false if it is not
valid."
  (declare (type (or null cstring) groups))
  ;; Ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (null userspec)
      t
      (multiple-value-bind (uid gid err warn) (parse-user-spec userspec)
        (when err
          (diag "~a" err))
        (unless (and err (not warn))
          (let ((prev-uid (ids-uid ids)))
            (setf (ids-uid ids) uid)
            (when (and prev-uid (not (eql uid prev-uid)))
              (setf (ids-gid ids) nil
                    (ids-gid-inferred ids) nil
                    (ids-username ids) nil)
              (when (null groups)
                (setf (ids-outer-gids ids) nil
                      (ids-outer-gids-p ids) nil)))
            (when gid
              (setf (ids-gid ids) gid
                    (ids-gid-inferred ids) nil)))
          t))))

(defun %complete-from-passwd (ids groups)
  "Fill in IDS from the passwd entry.  Return false if no group can be found."
  (declare (type (or null cstring) groups))
  ;; sb-posix takes and returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((uid (ids-uid ids))
        (wanted (or (null (ids-gid ids)) (ids-gid-inferred ids))))
    (if (not (and uid (or (null groups) wanted)))
        t
        (multiple-value-bind (pw err) (lookup-pwuid uid)
          (cond
            (pw
             (when wanted
               (setf (ids-gid ids) (user-entry-gid pw)))
             (setf (ids-username ids) (user-entry-name pw))
             t)
            ((ids-gid ids) t)
            (t
             (diag-errno (or err 0) "no group specified for unknown ~
                                     uid: ~d" uid)
             nil))))))

(defun %given-groups (ids groups)
  "Return the gids --groups names, whether to set them, and success."
  (declare (type (or null cstring) groups))
  ;; Group ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((outer-p (ids-outer-gids-p ids)))
    (multiple-value-bind (gids ok)
        (parse-additional-groups groups :show-errors (not outer-p))
      (cond (ok (values gids t t))
            (outer-p (values (ids-outer-gids ids) t t))
            (t (values nil nil nil))))))

(defun %user-supplementary-groups (ids)
  "Return the gids of the user, whether to set them, and success."
  ;; Group ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gids gerr)
      (user-groups (ids-username ids) (ids-gid ids))
    (cond
      ((not (eq gids :error)) (values gids t t))
      ((ids-outer-gids-p ids) (values (ids-outer-gids ids) t t))
      (t
       (diag-errno (or gerr 0) "failed to get supplemental groups")
       (values nil nil nil)))))

(defun %choose-groups (ids groups)
  "Return the supplementary gids, whether to set them, and success."
  (declare (type (or null cstring) groups))
  (cond
    ((and groups (plusp (length groups))) (%given-groups ids groups))
    (groups (values nil t t))
    ((and (ids-gid ids) (ids-username ids)) (%user-supplementary-groups ids))
    (t (values (ids-outer-gids ids) nil t))))

(defun %set-supplementary-groups (ids groups)
  "Set the supplementary groups; diagnose and return false on failure."
  (declare (type (or null cstring) groups))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gids set-p ok) (%choose-groups ids groups)
    (cond
      ((not ok) nil)
      ((not (or (ids-uid ids) groups set-p)) t)
      (t
       (let ((err (apply-setgroups gids)))
         (when err
           (diag-errno err "failed to set supplemental groups"))
         (not err))))))

(defun %set-ids (ids)
  "Change to the group and user of IDS.  On failure, print a message and return
false."
  ;; sb-posix takes boxed ids.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((change (function id label)
           (declare (type function function))
           (or (null id)
               (handler-case (progn (funcall function id) t)
                 (sb-posix:syscall-error (e)
                   (diag-errno (sb-posix:syscall-errno e)
                               "failed to set ~a-ID" label)
                   nil)))))
    (and (change #'sb-posix:setgid (ids-gid ids) "group")
         (change #'sb-posix:setuid (ids-uid ids) "user"))))

(defun %run-in-root (config ids)
  "Switch to the ids in IDS and execute the command of CONFIG.  Return the exit
status."
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; The command defaults to "$SHELL -i", or "/bin/sh -i".
  (let ((command (or (chroot-config-command config)
                     (list (or (sb-ext:posix-getenv "SHELL") "/bin/sh") "-i")))
        (groups (chroot-config-groups config)))
    (if (not (and (%parse-spec-inside ids (chroot-config-userspec config)
                                      groups)
                  (%complete-from-passwd ids groups)
                  (%set-supplementary-groups ids groups)
                  (%set-ids ids)))
        +exit-canceled+
        (let ((err (exec-command command)))
          (diag-errno err "failed to run command ~a"
                      (quote-arg (first command)))
          (if (= err sb-posix:enoent)
              +exit-enoent+
              +exit-cannot-invoke+)))))

(defun run (config)
  "Execute chroot according to CONFIG.  Only returns on failure, with the exit
status."
  (let* ((newroot (chroot-config-newroot config))
         (skip-chdir (chroot-config-skip-chdir config))
         (old-root (is-root-p newroot))
         (ids (make-ids)))
    (cond
      ((and (not old-root) skip-chdir)
       (diag "option --skip-chdir only permitted if NEWROOT is old '/'")
       (write-try-help *invocation-name*)
       +exit-canceled+)
      (t
       (unless old-root
         (%lookup-outside ids (chroot-config-userspec config)
                          (chroot-config-groups config))
         (%lookup-groups-outside ids (chroot-config-groups config)))
       (if (%enter-root newroot skip-chdir)
           (%run-in-root config ids)
           +exit-canceled+)))))

;;; driver.cl ends here
