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

;;; The current security context, and building and installing a new one.

;;; Code:

(in-package :runcon.api)

(declaim (optimize (speed 3) (safety 1)))

(defun get-current-context ()
  "Return (values context-string nil) on success or (values nil errno) on
failure."
  ;; dlsym'ed SELinux entry points and their out-parameters are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (selinux-function "getcon")))
    (unless fn
      (return-from get-current-context (values nil +enotsup+)))
    (sb-alien:with-alien ((con sb-sys:system-area-pointer (null-sap)))
      (clear-errno)
      (let ((r (sb-alien:alien-funcall
                (sb-alien:sap-alien
                 fn (function sb-alien:int (* sb-sys:system-area-pointer)))
                (sb-alien:addr con)))
            (err (errno)))
        (if (< r 0)
            (values nil (if (zerop err) +enotsup+ err))
            (prog1 (values (sap-byte-string con) nil)
              (free-context con)))))))

;;; Building the new context.  dlsym'ed SELinux entry points and their
;;; out-parameters are raw pointers.

(defun %require-selinux ()
  "Exit unless SELinux is there."
  (unless (selinux-enabled-p)
    (%need-selinux)))

(defun %file-context-or-exit (path)
  "Return the context of the file PATH, or exit."
  (declare (type string path))
  ;; The context is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (context err) (file-context path t)
    (unless context
      (diag-errno err "failed to get security context of ~a"
                  (quoteaf-arg path))
      (maybe-exit +exit-canceled+))
    context))

(defun %process-class ()
  "Return the SELinux security class of processes."
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (clear-errno)
  (let ((class (sb-alien:alien-funcall
                (sb-alien:sap-alien
                 (%function "string_to_security_class")
                 (function sb-alien:unsigned-short sb-alien:c-string))
                "process")))
    (when (zerop class)
      (diag-errno (errno) "failed to compute a new context")
      (maybe-exit +exit-canceled+))
    class))

(defun %compute-create (base file-context out)
  "Store in OUT the context BASE gets on running a FILE-CONTEXT file."
  (declare (type string base file-context))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%function "security_compute_create"))
        (class (%process-class)))
    (clear-errno)
    (when (/= 0 (sb-alien:alien-funcall
                 (sb-alien:sap-alien
                  fn (function sb-alien:int sb-alien:c-string
                               sb-alien:c-string sb-alien:unsigned-short
                               (* sb-sys:system-area-pointer)))
                 base file-context class out))
      (diag-errno (errno) "failed to compute a new context")
      (maybe-exit +exit-canceled+))))

(defun %transition-context (base path)
  "Return the context BASE moves to when it runs the file PATH."
  (declare (type string base)
           (type string path))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((file (%file-context-or-exit path)))
    (sb-alien:with-alien
        ((new-context sb-sys:system-area-pointer (null-sap)))
      (unwind-protect
           (progn
             (%compute-create base file (sb-alien:addr new-context))
             (sap-byte-string new-context))
        (free-context new-context)))))

(defun %base-context (explicit-context compute-trans-p cmd-path)
  "Return the context the changes start from.

The arguments are as for APPLY-SELINUX-CONTEXT."
  (or explicit-context
      (multiple-value-bind (current err) (get-current-context)
        (unless current
          (diag-errno err "failed to get current context")
          (maybe-exit +exit-canceled+))
        (if compute-trans-p
            (%transition-context current cmd-path)
            current))))

(defun %new-context (string)
  "Return a context object for STRING, or exit."
  (declare (type string string))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%function "context_new")))
    (clear-errno)
    (let ((context (sb-alien:alien-funcall
                    (sb-alien:sap-alien
                     fn (function sb-sys:system-area-pointer sb-alien:c-string))
                    string)))
      (when (sb-sys:sap= context (null-sap))
        (diag-errno (errno) "failed to create security context: ~a"
                    (quote-arg string))
        (maybe-exit +exit-canceled+))
      context)))

(defun %set-part (context function-name value label)
  "Set the part LABEL of CONTEXT to VALUE, if there is a VALUE."
  (declare (type sb-sys:system-area-pointer context)
           (type simple-string function-name)
           (type simple-string label))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when value
    (let ((fn (%function function-name)))
      (clear-errno)
      (when (/= 0 (sb-alien:alien-funcall
                   (sb-alien:sap-alien
                    fn (function sb-alien:int sb-sys:system-area-pointer
                                 sb-alien:c-string))
                   context value))
        (diag-errno (errno) "failed to set new ~a: ~a" label (quote-arg value))
        (maybe-exit +exit-canceled+)))))

(defun %context-string (context)
  "Return CONTEXT written out as a string, or exit."
  (declare (type sb-sys:system-area-pointer context))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%function "context_str")))
    (clear-errno)
    (or (sb-alien:alien-funcall
         (sb-alien:sap-alien
          fn (function (sb-alien:c-string :external-format :latin-1)
                       sb-sys:system-area-pointer))
         context)
        (progn
          (diag-errno (errno) "failed to get context string")
          (maybe-exit +exit-canceled+)))))

(defun %call-with-string (function-name string)
  "Pass STRING to the SELinux function FUNCTION-NAME; return result and errno."
  (declare (type simple-string function-name))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (%function function-name)))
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
      (maybe-exit +exit-canceled+)))
  (multiple-value-bind (result err) (%call-with-string "setexeccon" string)
    (when (/= result 0)
      (diag-errno err "unable to set security context ~a" (quote-arg string))
      (maybe-exit +exit-canceled+))))

(defun %free-context-object (context)
  "Release the context object CONTEXT, if there is one."
  (declare (type sb-sys:system-area-pointer context))
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (selinux-function "context_free")))
    (when (and fn (not (sb-sys:sap= context (null-sap))))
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
  (let ((context (null-sap)))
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

;;; api.cl ends here
