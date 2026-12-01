;;; common.cl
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

;;; Foreign bindings (statx, statfs, localtime_r, strftime, realpath,
;;; fchdir, dlopen/dlsym, write), constants, raw output buffer, and quoting.

;;; Code:

(in-package :stat.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype u64 () '(unsigned-byte 64))
(deftype s64 () '(signed-byte 64))
(deftype u32 () '(unsigned-byte 32))

(defconstant +lc-all+ 6)
(defconstant +rtld-lazy+ 1)

(defconstant +at-fdcwd+ -100)
(defconstant +at-symlink-nofollow+ #x100)
(defconstant +at-no-automount+ #x800)
(defconstant +at-empty-path+ #x1000)
(defconstant +at-statx-force-sync+ #x2000)
(defconstant +at-statx-dont-sync+ #x4000)

(defconstant +statx-mode+ #x0002)
(defconstant +statx-nlink+ #x0004)
(defconstant +statx-uid+ #x0008)
(defconstant +statx-gid+ #x0010)
(defconstant +statx-atime+ #x0020)
(defconstant +statx-mtime+ #x0040)
(defconstant +statx-ctime+ #x0080)
(defconstant +statx-ino+ #x0100)
(defconstant +statx-size+ #x0200)
(defconstant +statx-blocks+ #x0400)
(defconstant +statx-basic-stats+ #x07ff)
(defconstant +statx-btime+ #x0800)

(defconstant +s-ifmt+ #xf000)
(defconstant +s-ififo+ #x1000)
(defconstant +s-ifchr+ #x2000)
(defconstant +s-ifdir+ #x4000)
(defconstant +s-ifblk+ #x6000)
(defconstant +s-ifreg+ #x8000)
(defconstant +s-iflnk+ #xa000)
(defconstant +s-ifsock+ #xc000)

(defvar *invocation-name* "stat"
  "argv[0] as typed, which getopt-style diagnostics and usage use.")

(defstruct (stat-config (:copier nil))
  (action :stat :type (member :stat :help :version))
  (follow-links-p nil :type boolean)
  (file-system-p nil :type boolean)
  (terse-p nil :type boolean)
  (interpret-escapes-p nil :type boolean)
  (format-str nil :type (or null string))
  (trailing-delim "" :type string)
  (cached-mode :default :type (member :default :never :always))
  (files nil :type list))

(declaim (inline %statx))
(sb-alien:define-alien-routine ("statx" %statx) sb-alien:int
  (dirfd sb-alien:int)
  (pathname sb-alien:c-string)
  (flags sb-alien:int)
  (mask sb-alien:unsigned-int)
  (statxbuf sb-sys:system-area-pointer))

(declaim (inline %statfs))
(sb-alien:define-alien-routine ("statfs" %statfs) sb-alien:int
  (path sb-alien:c-string)
  (buf sb-sys:system-area-pointer))

(declaim (inline %realpath))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("realpath" %realpath)
      sb-sys:system-area-pointer
    (path sb-alien:c-string)
    (resolved sb-sys:system-area-pointer)))

(defun c-decimal-point ()
  ;; The locale's decimal point comes back through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lconv (%localeconv))
         (dp-addr (sb-sys:sap-ref-64 lconv 0))
         (dp (sap-byte-string (sb-sys:int-sap dp-addr))))
    (if (and dp (plusp (length dp))) dp ".")))

;;; common.cl ends here
