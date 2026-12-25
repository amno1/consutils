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

;;; Pure and system-level operations for chroot: root check, userspec parsing,
;;; supplementary group list parsing, group lookups, setgroups, and execvp.

;;; Code:

(in-package :chroot.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype gid () '(unsigned-byte 32))

;; The C string is looked at where it is, so nothing has to be decoded and no
;; error can arise.  It is called once, so there is nothing to gain by
;; declaring it inline.
(defun is-root-p (dir)
  "Return T if DIR resolves canonically to \"/\"."
  ;; canonicalize_file_name returns a raw pointer it allocated.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (%canonicalize-file-name dir)))
    (unless (sb-sys:sap= name (sb-sys:int-sap 0))
      (prog1 (and (= (sb-sys:sap-ref-8 name 0) (char-code #\/))
                  (zerop (sb-sys:sap-ref-8 name 1)))
        (%free name)))))

(defun %parse-id-number (str)
  "Parse STR as an unsigned 32-bit decimal ID (xstrtoul base 10), rejecting -1.
   Returns (VALUES ID-OR-NIL NONWS-START)."
  (with-cstrings (str)
    (let* ((len (length str))
           (start (or (position-if-not (lambda (c)
                                         (whitespace-char-p c :ascii))
                                       str)
                      len))
           (i start))
      (declare (type (integer 0 #.array-dimension-limit) len start i))
      (when (and (< i len) (char= (char str i) #\+))
        (incf i))
      (when (= i len)
        (return-from %parse-id-number (values nil start)))
      (loop with acc of-type (integer 0 4294967294) = 0
            for k fixnum from i below len
            for c = (char str k)
            unless (decimal-digit-char-p c :ascii)
              do (return-from %parse-id-number (values nil start))
            do (let ((d (- (char-code c) 48)))
                 (when (or (> acc 429496729)
                           (and (= acc 429496729) (> d 4)))
                   (return-from %parse-id-number (values nil start)))
                 (setf acc (+ (* acc 10) d)))
            finally (return (values acc start))))))

(defun %resolve-user-part (u sep-pos has-group)
  "Resolve user token U. Returns (VALUES UID INFERRED-GID ERR-MSG)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw syserr)
      (when (char/= (char u 0) #\+)
        (lookup-pwnam u))
    (when pw
      (return-from %resolve-user-part
        (values (the gid (user-entry-uid pw))
                (when (and (not has-group) sep-pos)
                  (the gid (user-entry-gid pw)))
                nil)))
    (when syserr
      (return-from %resolve-user-part (values nil nil (strerror syserr)))))
  (let ((n (%parse-id-number u)))
    (cond ((null n) (values nil nil "invalid user"))
          ((and sep-pos (not has-group)) (values nil nil "invalid spec"))
          (t (values n nil nil)))))

(defun %resolve-group-part (g)
  "Resolve group token G. Returns (VALUES GID ERR-MSG)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gr syserr)
      (when (char/= (char g 0) #\+)
        (lookup-grnam g))
    (when gr
      (return-from %resolve-group-part
        (values (the gid (group-entry-gid gr)) nil)))
    (when syserr
      (return-from %resolve-group-part (values nil (strerror syserr)))))
  (let ((n (%parse-id-number g)))
    (if n
        (values n nil)
        (values nil "invalid group"))))

(defun %parse-with-separator (spec sep-pos)
  "Parse SPEC with optional separator index SEP-POS.
   Returns (VALUES UID GID ERROR-MSG)."
  (with-cstrings (spec)
    (let* ((u (cond ((null sep-pos) (and (plusp (length spec)) spec))
                    ((plusp sep-pos) (subseq spec 0 sep-pos))
                    (t nil)))
           (g (unless (or (null sep-pos) (= (1+ sep-pos) (length spec)))
                (subseq spec (1+ sep-pos))))
           (uid nil)
           (gid nil)
           (err nil))
      (declare (type (or null fixnum) sep-pos)
               (type (or null gid) uid gid))
      (when u
        (multiple-value-setq (uid gid err) (%resolve-user-part u sep-pos g)))
      (when (and g (null err))
        (multiple-value-bind (resolved-gid gerr) (%resolve-group-part g)
          (if resolved-gid
              (setf gid resolved-gid)
              (setf err gerr))))
      (values uid gid err))))

(defun %parse-dotted (spec)
  "Read SPEC as USER.GROUP and return its ids, or NIL if it does not have that
form."
  (declare (type cstring spec))
  ;; Ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dot (position #\. spec)))
    (when dot
      (multiple-value-bind (uid gid err) (%parse-with-separator spec dot)
        (unless err
          (values uid gid t))))))

(defun parse-user-spec (spec)
  "Parse USER[:GROUP] (or legacy USER.GROUP) spec.
   Returns (VALUES UID GID ERROR-MSG WARN-P)."
  ;; Ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (let ((colon (position #\: spec)))
      (multiple-value-bind (uid gid err) (%parse-with-separator spec colon)
        ;; A user name may contain a dot, so we try this form second.
        (when (and err (not colon))
          (multiple-value-bind (dot-uid dot-gid found) (%parse-dotted spec)
            (when found
              (return-from parse-user-spec
                (values dot-uid dot-gid "warning: '.' should be ':'" t)))))
        (values uid gid err nil)))))

(defun %lookup-group-token (tok)
  "Resolve supplementary group token TOK to (VALUES GID ERRNO)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (num start) (%parse-id-number tok)
    (let ((lookup-key (cond ((null num) tok)
                            ((and (< start (length tok))
                                  (char/= (char tok start) #\+))
                             (if (plusp start)
                                 (subseq tok start)
                                 tok)))))
      (multiple-value-bind (gr err)
          (when lookup-key (lookup-grnam lookup-key))
        (cond (gr (values (the gid (group-entry-gid gr)) nil))
              (num (values num nil))
              (t (values nil err)))))))

(defun %group-or-complain (token show-errors)
  "Return the gid of TOKEN, or NIL.  If SHOW-ERRORS is true, print a message
when there is none."
  (declare (type cstring token))
  ;; Group ids and errnos are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gid err) (%lookup-group-token token)
    (when (and (not gid) show-errors)
      (diag-errno (or err 0) "invalid group ~a" (quote-arg token)))
    gid))

(defun parse-additional-groups (groups-str &key show-errors)
  "Parse comma-separated supplementary group names/IDs.
   Returns (VALUES GID-LIST OK-P)."
  (with-cstrings (groups-str)
    (let ((tokens (split-string groups-str #\,))
          (ok t))
      (declare (type list tokens))
      (let ((gids (loop for token in tokens
                        for gid = (%group-or-complain (cstr token) show-errors)
                        if gid
                          collect gid
                        else
                          do (setf ok nil))))
        (when (and ok (null gids))
          (setf ok nil)
          (when show-errors
            (diag "invalid group list ~a" (quote-arg groups-str))))
        (values gids ok)))))

(defun apply-setgroups (gids)
  "Call setgroups(2) with GIDS list. Returns NIL on success, or ERRNO."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length gids)))
    (if (zerop n)
        (if (zerop (%setgroups 0 (sb-sys:int-sap 0)))
            nil
            (errno))
        (let ((buf (make-array n :element-type '(unsigned-byte 32)
                                 :initial-contents gids)))
          (if (zerop (sb-sys:with-pinned-objects (buf)
                       (%setgroups n (sb-sys:vector-sap buf))))
              nil
              (errno))))))

(defun %executable-file-p (path)
  "Return T if PATH resolves to an executable regular file."
  ;; sb-posix:access boxes the pathname.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (let ((status (path-status path)))
        (when (and status
                   (mode-type-p (file-status-mode status) +s-ifreg+))
          (sb-posix:access path sb-posix:x-ok)
          t))
    (error () nil)))

(defun find-chroot-program ()
  "Locate the standalone `chroot' executable (bin/, multi/, runtime dir, or
PATH)."
  ;; Pathname and probe operations box strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((exe (or sb-ext:*runtime-pathname* (first sb-ext:*posix-argv*)))
         (raw-dir (and exe (directory-namestring (pathname exe))))
         (exe-dir (and raw-dir (plusp (length raw-dir))
                       (string-right-trim "/" raw-dir)))
         (candidates
           (loop for dir in (remove nil (list *build-bin-dir* exe-dir))
                 nconc (list (format nil "~a/chroot" dir)
                             (format nil "~a/multi/chroot" dir)))))
    (or (find-if #'%executable-file-p candidates)
        "chroot")))

(defun spawn-chroot
    (newroot &key command userspec groups skip-chdir program-path
                  (wait t))
  "Spawn `chroot' cleanly in a child process without running Lisp after fork.

When WAIT is T (default), returns (VALUES EXIT-STATUS NIL 0) on child exit or
\(VALUES NIL FAIL-CODE ERRNO). When WAIT is NIL, returns (VALUES PID NIL 0) or
\(VALUES NIL FAIL-CODE ERRNO)."
  ;; Public API accepting arbitrary Lisp path/option values.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless (or (is-root-p newroot) (not skip-chdir))
    (error "chroot: --skip-chdir is only permitted when NEWROOT is \"/\""))
  (let* ((prog (or program-path (find-chroot-program)))
         (cmd-list (if (listp command) command (list command)))
         (argv (append (list prog)
                       (when userspec
                         (list (format nil "--userspec=~a" userspec)))
                       (when groups
                         (list (format nil "--groups=~a" groups)))
                       (when skip-chdir (list "--skip-chdir"))
                       (list "--" newroot)
                       cmd-list)))
    (multiple-value-bind (res stage-or-sig serr)
        (spawn-process argv :flags +spawn-reset-signals+ :wait wait)
      (cond
        ((integerp stage-or-sig)
         (values (if (integerp res) res (+ 128 stage-or-sig)) nil 0))
        ((and (null res)
              (or (null stage-or-sig) (eq stage-or-sig :already-reaped)))
         (diag-errno serr "cannot wait for ~a" (quote-arg prog))
         (values nil +exit-canceled+ serr))
        ((null res)
         (diag-errno serr "cannot run ~a" (quote-arg prog))
         (values nil
                 (if (eq stage-or-sig :execve)
                     (if (= serr sb-posix:enoent)
                         +exit-enoent+
                         +exit-cannot-invoke+)
                     +exit-canceled+)
                 serr))
        ((not wait)
         (values res nil 0))
        ((integerp res)
         (values res nil 0))
        (t
         (diag-errno serr "cannot wait for ~a" (quote-arg prog))
         (values nil +exit-canceled+ serr))))))

;;; api.cl ends here
