;;; repl.cl -- chroot as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:chroot.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun chroot:chroot (newroot &key command userspec groups skip-chdir
                                  program-path)
  "Run COMMAND (default \"$SHELL -i\") with root directory set to NEWROOT
in a child process. USERSPEC specifies USER[:GROUP], GROUPS specifies
comma-separated supplementary groups, and SKIP-CHDIR skips `chdir(\"/\")'
when NEWROOT is `/'. Returns the child exit status."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((conslib.common:*program-name* "chroot"))
    (multiple-value-bind (status code)
        (chroot.api:spawn-chroot newroot
                                 :command (conslib.lisp:ensure-list command)
                                 :userspec userspec
                                 :groups groups
                                 :skip-chdir skip-chdir
                                 :program-path program-path
                                 :wait t)
      (or status code))))

;;; repl.cl ends here
