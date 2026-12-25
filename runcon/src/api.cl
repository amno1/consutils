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

(sb-alien:define-alien-type %byte-c-string
  (sb-alien:c-string :external-format :latin-1))

(defun %null-sap-p (sap)
  "Return true if SAP is a null pointer."
  (declare (type sb-sys:system-area-pointer sap))
  (sb-sys:sap= sap (null-sap)))

(defun %fail-errno (err control &rest args)
  "Report ERR with CONTROL and ARGS and exit with +EXIT-CANCELED+."
  (apply #'diag-errno err control args)
  (maybe-exit +exit-canceled+))

(defun get-current-context ()
  "Return (values context-string nil) on success or (values nil errno) on
failure."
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
            (unwind-protect
                 (values (sap-byte-string con) nil)
              (free-context con)))))))

;;; Building the new context.

(defun %require-selinux ()
  "Exit unless SELinux is there."
  (unless (selinux-enabled-p)
    (%need-selinux)))

(defun %file-context-or-exit (path)
  "Return the context of the file PATH, or exit."
  (declare (type string path))
  (multiple-value-bind (context err) (file-context path t)
    (unless context
      (%fail-errno err "failed to get security context of ~a"
                   (quoteaf-arg path)))
    context))

(defun %process-class ()
  "Return the SELinux security class of processes."
  (clear-errno)
  (let ((class (sb-alien:alien-funcall
                (sb-alien:sap-alien
                 (%function "string_to_security_class")
                 (function sb-alien:unsigned-short %byte-c-string))
                "process")))
    (when (zerop class)
      (%fail-errno (errno) "failed to compute a new context"))
    class))

(defun %compute-create (base file-context out)
  "Store in OUT the context that BASE gets when it runs a file labelled
FILE-CONTEXT."
  (declare (type string base file-context))
  (let ((fn (%function "security_compute_create"))
        (class (%process-class)))
    (clear-errno)
    (when (/= 0 (sb-alien:alien-funcall
                 (sb-alien:sap-alien
                  fn (function sb-alien:int %byte-c-string
                               %byte-c-string sb-alien:unsigned-short
                               (* sb-sys:system-area-pointer)))
                 base file-context class out))
      (%fail-errno (errno) "failed to compute a new context"))))

(defun %transition-context (base path)
  "Return the context BASE moves to when it runs the file PATH."
  (declare (type string base)
           (type string path))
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
          (%fail-errno err "failed to get current context"))
        (if compute-trans-p
            (%transition-context current cmd-path)
            current))))

(defun %new-context (string)
  "Return a context object for STRING, or exit."
  (declare (type string string))
  (let ((fn (%function "context_new")))
    (clear-errno)
    (let ((context (sb-alien:alien-funcall
                    (sb-alien:sap-alien
                     fn (function sb-sys:system-area-pointer %byte-c-string))
                    string)))
      (when (%null-sap-p context)
        (%fail-errno (errno) "failed to create security context: ~a"
                     (quote-arg string)))
      context)))

(defun %set-part (context function-name value label)
  "Set the part LABEL of CONTEXT to VALUE, if there is a VALUE."
  (declare (type sb-sys:system-area-pointer context)
           (type simple-string function-name)
           (type simple-string label))
  (when value
    (let ((fn (%function function-name)))
      (clear-errno)
      (when (/= 0 (sb-alien:alien-funcall
                   (sb-alien:sap-alien
                    fn (function sb-alien:int sb-sys:system-area-pointer
                                 %byte-c-string))
                   context value))
        (%fail-errno (errno) "failed to set new ~a: ~a"
                     label (quote-arg value))))))

(defun %context-string (context)
  "Return CONTEXT written out as a string, or exit."
  (declare (type sb-sys:system-area-pointer context))
  (let ((fn (%function "context_str")))
    (clear-errno)
    (or (sb-alien:alien-funcall
         (sb-alien:sap-alien
          fn (function %byte-c-string sb-sys:system-area-pointer))
         context)
        (%fail-errno (errno) "failed to get context string"))))

(defun %call-with-string (function-name string)
  "Pass STRING to the SELinux function FUNCTION-NAME; return result and errno."
  (declare (type simple-string function-name))
  (let ((fn (%function function-name)))
    (clear-errno)
    (let ((result (sb-alien:alien-funcall
                   (sb-alien:sap-alien
                    fn (function sb-alien:int %byte-c-string))
                   string)))
      (values result (errno)))))

(defun %install-context (string)
  "Check the context STRING and have the next program run in it."
  (declare (type string string))
  (multiple-value-bind (result err)
      (%call-with-string "security_check_context" string)
    (when (< result 0)
      (%fail-errno err "invalid context: ~a" (quote-arg string))))
  (multiple-value-bind (result err) (%call-with-string "setexeccon" string)
    (when (/= result 0)
      (%fail-errno err "unable to set security context ~a"
                   (quote-arg string)))))

(defun %free-context-object (context)
  "Release the context object CONTEXT, if there is one."
  (declare (type sb-sys:system-area-pointer context))
  (unless (%null-sap-p context)
    (let ((fn (selinux-function "context_free")))
      (when fn
        (sb-alien:alien-funcall
         (sb-alien:sap-alien
          fn (function sb-alien:void sb-sys:system-area-pointer))
         context)))))

(defun compute-selinux-context (role type user range compute-trans-p
                                explicit-context cmd-path)
  "Compute and validate the target SELinux context string without installing it.
Signals EXIT-ERROR or exits 125 according to *EXIT-ON-ERROR*."
  (%require-selinux)
  (let ((context (null-sap))
        (str nil))
    (unwind-protect
         (progn
           (setf context (%new-context
                          (%base-context explicit-context compute-trans-p
                                         cmd-path)))
           (%set-part context "context_user_set" user "user")
           (%set-part context "context_type_set" type "type")
           (%set-part context "context_range_set" range "range")
           (%set-part context "context_role_set" role "role")
           (setf str (%context-string context))
           (multiple-value-bind (result err)
               (%call-with-string "security_check_context" str)
             (when (< result 0)
               (%fail-errno err "invalid context: ~a" (quote-arg str))))
           str)
      (%free-context-object context))))

(defun apply-selinux-context (role type user range compute-trans-p
                              explicit-context cmd-path)
  "Compute, validate, and setexeccon for the new context.  Exits 125 on failure.

ROLE, TYPE, USER and RANGE are the parts to change, or NIL.
COMPUTE-TRANS-P  says to start from the transition CMD-PATH causes.
EXPLICIT-CONTEXT is a whole context to use instead of the current one."
  (let ((str (compute-selinux-context role type user range compute-trans-p
                                      explicit-context cmd-path)))
    (multiple-value-bind (result err) (%call-with-string "setexeccon" str)
      (when (/= result 0)
        (%fail-errno err "unable to set security context ~a"
                     (quote-arg str))))))

(defun spawn-runcon
    (command &key role type user range compute context (wait t))
  "Spawn COMMAND in a child process under the computed/explicit SELinux context
via /proc/thread-self/attr/exec without mutating the host process context.

When WAIT is T (default), returns (VALUES EXIT-STATUS NIL 0) or
\(VALUES NIL FAIL-CODE ERRNO). When WAIT is NIL, returns (VALUES PID NIL 0) or
\(VALUES NIL FAIL-CODE ERRNO)."
  ;; Public API: accepts arbitrary context designators and exit statuses.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((cmd-list (if (listp command) command (list command))))
    (unless (and cmd-list (first cmd-list))
      (diag "no command specified")
      (return-from spawn-runcon (values nil +exit-canceled+ 0)))
    (let ((ctx-str (compute-selinux-context role type user range compute
                                            context (first cmd-list))))
      (multiple-value-bind (res stage-or-sig serr)
          (spawn-process cmd-list
                         :flags +spawn-reset-signals+
                         :exec-context ctx-str
                         :wait wait)
        (cond
          ((null res)
           (let ((code (cond
                         ((eq stage-or-sig :setexeccon)
                          (diag-errno serr "unable to set security context ~a"
                                      (quote-arg ctx-str))
                          +exit-canceled+)
                         ((eq stage-or-sig :execve)
                          (diag-errno serr "~a" (quote-arg (first cmd-list)))
                          (if (= serr sb-posix:enoent)
                              +exit-enoent+
                              +exit-cannot-invoke+))
                         (t
                          (diag-errno serr "cannot execute ~a"
                                      (quote-arg (first cmd-list)))
                          +exit-canceled+))))
             (values nil code serr)))
          ((not wait)
           (values res nil 0))
          ((or (integerp res) (integerp stage-or-sig))
           (values (or res (+ 128 stage-or-sig)) nil 0))
          (t
           (diag-errno serr "cannot wait for ~a" (quote-arg (first cmd-list)))
           (values nil +exit-canceled+ serr)))))))

;;; api.cl ends here
