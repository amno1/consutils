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
   Returns the integer or NIL."
  (with-cstrings (str)
    (let* ((len (length str))
           (i (or (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                                   str)
                  len)))
      (when (and (< i len) (char= (char str i) #\+))
        (incf i))
      (when (and (< i len)
                 (loop for k fixnum from i below len
                       always (decimal-digit-char-p (char str k) :ascii)))
        (let ((n (parse-integer str :start i)))
          (when (typep n '(integer 0 4294967294))
            n))))))

(defun %resolve-user-part (u sep-pos has-group)
  "Resolve user token U. Returns (VALUES UID INFERRED-GID ERR-MSG)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw syserr)
      (when (char/= (char u 0) #\+)
        (lookup-pwnam u))
    (when pw
      (return-from %resolve-user-part
        (values (the gid (sb-posix:passwd-uid pw))
                (when (and (not has-group) sep-pos)
                  (the gid (sb-posix:passwd-gid pw)))
                nil)))
    (when syserr
      (return-from %resolve-user-part (values nil nil (strerror syserr)))))
  (when (and sep-pos (not has-group))
    (return-from %resolve-user-part (values nil nil "invalid spec")))
  (let ((n (%parse-id-number u)))
    (if n
        (values n nil nil)
        (values nil nil "invalid user"))))

(defun %resolve-group-part (g)
  "Resolve group token G. Returns (VALUES GID ERR-MSG)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gr syserr)
      (when (char/= (char g 0) #\+)
        (lookup-grnam g))
    (when gr
      (return-from %resolve-group-part
        (values (the gid (sb-posix:group-gid gr)) nil)))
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
  "Return the ids of SPEC read as USER.GROUP, or NIL if it is not that."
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
        ;; A user name may have a dot in it, so that comes second.
        (when (and err (not colon))
          (multiple-value-bind (dot-uid dot-gid found) (%parse-dotted spec)
            (when found
              (return-from parse-user-spec
                (values dot-uid dot-gid "warning: '.' should be ':'" t)))))
        (values uid gid err nil)))))

(defun %lookup-group-token (tok)
  "Resolve supplementary group token TOK to (VALUES GID ERRNO)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((num (%parse-id-number tok))
         (trimmed (string-left-trim '(#\Space #\Tab #\Newline #\Return) tok))
         (lookup-key (cond ((null num) tok)
                           ((and (plusp (length trimmed))
                                 (char/= (char trimmed 0) #\+))
                            trimmed))))
    (multiple-value-bind (gr err)
        (when lookup-key (lookup-grnam lookup-key))
      (cond (gr (values (the gid (sb-posix:group-gid gr)) nil))
            (num (values num nil))
            (t (values nil err))))))

(defun %group-or-complain (token show-errors)
  "Return the gid of TOKEN, or NIL, saying so if SHOW-ERRORS."
  (declare (type cstring token))
  ;; Group ids and errnos are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gid err) (%lookup-group-token token)
    (when (and (not gid) show-errors)
      (diag-errno (or err (errno)) "invalid group ~a" (quote-arg token)))
    gid))

(defun parse-additional-groups (groups-str &key show-errors)
  "Parse comma-separated supplementary group names/IDs.
   Returns (VALUES GID-LIST OK-P)."
  (with-cstrings (groups-str)
    (let* ((tokens (split-string groups-str #\,))
           (gids (loop for token in tokens
                       for gid = (%group-or-complain (cstr token) show-errors)
                       when gid
                         collect gid))
           (ok (= (length gids) (length tokens))))
      (declare (type list tokens))
      (when (and ok (null gids))
        (setf ok nil)
        (when show-errors
          (diag "invalid group list ~a" (quote-arg groups-str))))
      (values gids ok))))

(defun apply-setgroups (gids)
  "Call setgroups(2) with GIDS list. Returns NIL on success, or ERRNO."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length gids)))
    (if (zerop n)
        (if (zerop (%setgroups 0 (sb-sys:int-sap 0)))
            nil
            (errno))
        (let ((buf (make-array n :element-type '(unsigned-byte 32))))
          (loop for g in gids for i from 0
                do (setf (aref buf i) g))
          (if (zerop (sb-sys:with-pinned-objects (buf)
                       (%setgroups n (sb-sys:vector-sap buf))))
              nil
              (errno))))))

;;; api.cl ends here
