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
           (i 0))
      (loop while (and (< i len)
                       (case (char str i)
                         ((#\Space #\Tab #\Newline #\Return) t)))
            do (incf i))
      (when (and (< i len) (char= (char str i) #\+))
        (incf i))
      (when (and (< i len) (every #'digit-char-p (subseq str i)))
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

;; can we rewrite this without this big cascade of forms?
(defun parse-user-spec (spec)
  "Parse USER[:GROUP] (or legacy USER.GROUP) spec.
   Returns (VALUES UID GID ERROR-MSG WARN-P)."
  (with-cstrings (spec)
    (let ((colon (position #\: spec)))
      (multiple-value-bind (uid gid err) (%parse-with-separator spec colon)
        (when (and (null colon) err)
          (let ((dot (position #\. spec)))
            (when dot
              (multiple-value-bind (duid dgid derr)
                  (%parse-with-separator spec dot)
                (unless derr
                  (return-from parse-user-spec
                    (values duid dgid "warning: '.' should be ':'" t)))))))
        (values uid gid err nil)))))

;; Neither Common Lisp nor SBCL has a public function that splits a string.
;; UIOP:SPLIT-STRING exists, but keeps empty pieces and takes UIOP along.
(defun %split-commas (str)
  "Split STR on commas, skipping empty tokens (matching strtok(buf, \",\"))."
  (with-cstrings (str)
    (loop for start of-type fixnum = 0 then (1+ end)
          for end = (position #\, str :start start)
          for token = (subseq str start end)
          when (plusp (length token))
            collect token
          while end)))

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
    (let* ((tokens (%split-commas groups-str))
           (gids (loop for token in tokens
                       for gid = (%group-or-complain (cstr token) show-errors)
                       when gid
                         collect gid))
           (ok (= (length gids) (length tokens))))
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

(declaim (inline exec-command))
(defun exec-command (args)
  "Replace current process via execvp(3) with ARGS list.
   Only returns on failure, returning ERRNO."
  (with-c-argv (ptrs args :utf-8)
    (%execvp (first args) ptrs)
    (errno)))

;;; api.cl ends here
