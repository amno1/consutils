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

;;; Dynamic libselinux binding via dlopen/dlsym (with gnulib ENOTSUP /
;;; non-SELinux fallbacks) and execv/execvp wrapper for runcon.

;;; Code:

(in-package :runcon.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *selinux-handle* nil)

(defun %ensure-libselinux ()
  ;; dlsym'ed SELinux entry points and their out-parameters are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless *selinux-handle*
    (let ((h (%dlopen "libselinux.so.1" +rtld-lazy+)))
      (setf *selinux-handle*
            (if (sb-sys:sap= h (sb-sys:int-sap 0)) :unavailable h))))
  (if (eq *selinux-handle* :unavailable)
      nil
      *selinux-handle*))

(defun %selinux-sym (name)
  ;; dlsym'ed SELinux entry points and their out-parameters are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((h (%ensure-libselinux)))
    (when h
      (let ((s (%dlsym h name)))
        (unless (sb-sys:sap= s (sb-sys:int-sap 0))
          s)))))

(defun selinux-enabled-p ()
  "Return T iff libselinux is available and is_selinux_enabled() == 1."
  (let ((fn (%selinux-sym "is_selinux_enabled")))
    (when fn
      (= 1 (sb-alien:alien-funcall
            (sb-alien:sap-alien fn (function sb-alien:int)))))))

(defun %freecon (ptr)
  (let ((fn (%selinux-sym "freecon")))
    (when (and fn (not (sb-sys:sap= ptr (sb-sys:int-sap 0))))
      (sb-alien:alien-funcall
       (sb-alien:sap-alien fn
                           (function sb-alien:void sb-sys:system-area-pointer))
       ptr))))

(defun get-current-context ()
  "Return (values context-string nil) on success or (values nil errno) on
failure."
  ;; dlsym'ed SELinux entry points and their out-parameters are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym "getcon")))
    (unless fn
      (return-from get-current-context (values nil +enotsup+)))
    (sb-alien:with-alien ((con sb-sys:system-area-pointer (sb-sys:int-sap 0)))
      (clear-errno)
      (let ((r (sb-alien:alien-funcall
                (sb-alien:sap-alien
                 fn (function sb-alien:int (* sb-sys:system-area-pointer)))
                (sb-alien:addr con)))
            (err (errno)))
        (if (< r 0)
            (values nil (if (zerop err) +enotsup+ err))
            (prog1 (values (sap-byte-string con) nil)
              (%freecon con)))))))

;;; Building the new context.  dlsym'ed SELinux entry points and their
;;; out-parameters are raw pointers.

(declaim (inline %null-pointer-p))
(defun %null-pointer-p (pointer)
  "Return true if POINTER is the C null pointer."
  (declare (type sb-sys:system-area-pointer pointer))
  (sb-sys:sap= pointer (sb-sys:int-sap 0)))

(declaim (inline %cancel))
(defun %cancel ()
  "Exit with the status runcon uses for its own failures."
  (maybe-exit +exit-canceled+))

(defun %require-selinux ()
  "Exit unless SELinux is there with every function that is always needed."
  (unless (selinux-enabled-p)
    (diag "~a may be used only on a SELinux kernel" *program-name*)
    (%cancel))
  (unless (and (%selinux-sym "context_new")
               (%selinux-sym "context_str")
               (%selinux-sym "security_check_context")
               (%selinux-sym "setexeccon"))
    (diag "~a may be used only on a SELinux kernel" *program-name*)
    (%cancel)))

(defun %get-file-context (path out)
  "Store the context of the file PATH in OUT, or exit."
  (declare (type string path))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym "getfilecon")))
    (clear-errno)
    (when (= -1 (sb-alien:alien-funcall
                 (sb-alien:sap-alien
                  fn (function sb-alien:int sb-alien:c-string
                               (* sb-sys:system-area-pointer)))
                 path out))
      (diag-errno (errno) "failed to get security context of ~a"
                  (quoteaf-arg path))
      (%cancel))))

(defun %process-class ()
  "Return the SELinux security class of processes."
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym "string_to_security_class")))
    (sb-alien:alien-funcall
     (sb-alien:sap-alien
      fn (function sb-alien:unsigned-short sb-alien:c-string))
     "process")))

(defun %compute-create (base file-context out)
  "Store in OUT the context BASE gets on running a FILE-CONTEXT file."
  (declare (type string base)
           (type sb-sys:system-area-pointer file-context))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym "security_compute_create")))
    (clear-errno)
    (let ((class (%process-class)))
      (when (/= 0 (sb-alien:alien-funcall
                   (sb-alien:sap-alien
                    fn (function sb-alien:int sb-alien:c-string
                                 sb-sys:system-area-pointer
                                 sb-alien:unsigned-short
                                 (* sb-sys:system-area-pointer)))
                   base file-context class out))
        (diag-errno (errno) "failed to compute a new context")
        (%cancel)))))

(defun %transition-context (base path)
  "Return the context BASE moves to when it runs the file PATH."
  (declare (type string base)
           (type string path))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien
      ((file-context sb-sys:system-area-pointer (sb-sys:int-sap 0))
       (new-context sb-sys:system-area-pointer (sb-sys:int-sap 0)))
    (unwind-protect
         (progn
           (%get-file-context path (sb-alien:addr file-context))
           (%compute-create base file-context (sb-alien:addr new-context))
           (sap-byte-string new-context))
      (%freecon file-context)
      (%freecon new-context))))

(defun %base-context (explicit-context compute-trans-p cmd-path)
  "Return the context the changes start from.

The arguments are as for APPLY-SELINUX-CONTEXT."
  (or explicit-context
      (multiple-value-bind (current err) (get-current-context)
        (unless current
          (diag-errno err "failed to get current context")
          (%cancel))
        (if compute-trans-p
            (%transition-context current cmd-path)
            current))))

(defun %new-context (string)
  "Return a context object for STRING, or exit."
  (declare (type string string))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym "context_new")))
    (clear-errno)
    (let ((context (sb-alien:alien-funcall
                    (sb-alien:sap-alien
                     fn (function sb-sys:system-area-pointer sb-alien:c-string))
                    string)))
      (when (%null-pointer-p context)
        (diag-errno (errno) "failed to create security context: ~a"
                    (quote-arg string))
        (%cancel))
      context)))

(defun %set-part (context function-name value label)
  "Set the part LABEL of CONTEXT to VALUE, if there is a VALUE."
  (declare (type sb-sys:system-area-pointer context)
           (type simple-string function-name)
           (type simple-string label))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when value
    (let ((fn (%selinux-sym function-name)))
      (clear-errno)
      (when (/= 0 (sb-alien:alien-funcall
                   (sb-alien:sap-alien
                    fn (function sb-alien:int sb-sys:system-area-pointer
                                 sb-alien:c-string))
                   context value))
        (diag-errno (errno) "failed to set new ~a: ~a" label (quote-arg value))
        (%cancel)))))

(defun %context-string (context)
  "Return CONTEXT written out as a string."
  (declare (type sb-sys:system-area-pointer context))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:alien-funcall
   (sb-alien:sap-alien
    (%selinux-sym "context_str")
    (function (sb-alien:c-string :external-format :latin-1)
              sb-sys:system-area-pointer))
   context))

(defun %call-with-string (function-name string)
  "Pass STRING to the SELinux function FUNCTION-NAME; return result and errno."
  (declare (type simple-string function-name))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym function-name)))
    (clear-errno)
    (let ((result (sb-alien:alien-funcall
                   (sb-alien:sap-alien
                    fn (function sb-alien:int sb-alien:c-string))
                   string)))
      (values result (errno)))))

(defun %install-context (string)
  "Check the context STRING and have the next program run in it."
  (declare (type string string))
  ;; Raw C results are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (result err)
      (%call-with-string "security_check_context" string)
    (when (< result 0)
      (diag-errno err "invalid context: ~a" (quote-arg string))
      (%cancel)))
  (multiple-value-bind (result err) (%call-with-string "setexeccon" string)
    (when (/= result 0)
      (diag-errno err "unable to set security context ~a" (quote-arg string))
      (%cancel))))

(defun %free-context-object (context)
  "Release the context object CONTEXT, if there is one."
  (declare (type sb-sys:system-area-pointer context))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%selinux-sym "context_free")))
    (when (and fn (not (%null-pointer-p context)))
      (sb-alien:alien-funcall
       (sb-alien:sap-alien
        fn (function sb-alien:void sb-sys:system-area-pointer))
       context))))

(defun apply-selinux-context (role type user range compute-trans-p
                              explicit-context cmd-path)
  "Compute, validate, and setexeccon for the new context.  Exits 125 on failure.

ROLE, TYPE, USER and RANGE are the parts to change, or NIL.
COMPUTE-TRANS-P  says to start from the transition CMD-PATH causes.
EXPLICIT-CONTEXT is a whole context to use instead of the current one."
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%require-selinux)
  (let ((context (sb-sys:int-sap 0)))
    (unwind-protect
         (progn
           (setf context (%new-context
                          (%base-context explicit-context compute-trans-p
                                         cmd-path)))
           (%set-part context "context_user_set" user "user")
           (%set-part context "context_type_set" type "type")
           (%set-part context "context_range_set" range "range")
           (%set-part context "context_role_set" role "role")
           (%install-context (%context-string context)))
      (%free-context-object context))))

(defun exec-command (argv-list &optional use-execv-p)
  "Execute COMMAND with ARGV-LIST via execv (if USE-EXECV-P) or execvp. Returns
errno on failure."
  (with-c-argv (aptrs argv-list)
    (if use-execv-p
        (%execv (first argv-list) aptrs)
        (%execvp (first argv-list) aptrs))
    (errno)))

;;; api.cl ends here
