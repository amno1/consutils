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

;;; Foreign bindings (stat, lstat, fnmatch, isatty, write, localtime_r, tzset,
;;; strftime, setlocale), diagnostics, quoting helpers, and byte helpers.

;;; Code:

(in-package :du.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *invocation-name* "du"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(defconstant +sizeof-stat+ 144)
(defconstant +sizeof-tm+ 56)
(defconstant +lc-all+ 6)

(declaim (inline %fnmatch))
(sb-alien:define-alien-routine ("fnmatch" %fnmatch) sb-alien:int
  (pattern sb-alien:c-string)
  (string sb-alien:c-string)
  (flags sb-alien:int))

(declaim (type (or null stream) *out-stream*))
(defvar *out-stream* nil)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (du-config (:copier nil))
    (null-terminate nil :type boolean)
    (all nil :type boolean)
    (apparent-size nil :type boolean)
    (block-size 1024 :type integer)
    (human-opts nil :type list)
    (total nil :type boolean)
    (max-depth nil :type (or null integer))
    (max-depth-specified nil :type boolean)
    (summarize nil :type boolean)
    (symlink-mode :physical)                ; :physical, :comfollow, :logical
    (count-links nil :type boolean)
    (one-file-system nil :type boolean)
    (separate-dirs nil :type boolean)
    (threshold 0 :type integer)
    (inodes nil :type boolean)
    (show-time nil :type boolean)
    (time-type :mtime)                      ; :mtime, :atime, :ctime
    (time-style nil :type (or null string))
    (time-format "%Y-%m-%d %H:%M" :type string)
    (excludes nil :type list)
    (files0-from nil :type (or null string))
    (files nil :type list)))

;;; common.cl ends here
