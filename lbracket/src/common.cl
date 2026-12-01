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

;;; Foreign bindings (stat, lstat, euidaccess, isatty, geteuid, getegid,
;;; strcoll, setlocale, write, __errno_location), diagnostics, and quoting
;;; helpers.

;;; Code:

(in-package :lbracket.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-true+ 0)
(defconstant +exit-false+ 1)
(defconstant +exit-failure+ 2)

(defconstant +lc-all+ 6)
(defconstant +sizeof-stat+ 144)

(defconstant +r-ok+ 4)
(defconstant +w-ok+ 2)
(defconstant +x-ok+ 1)

(defconstant +s-ifmt+  #xf000)
(defconstant +s-ififo+ #x1000)
(defconstant +s-ifchr+ #x2000)
(defconstant +s-ifdir+ #x4000)
(defconstant +s-ifblk+ #x6000)
(defconstant +s-ifreg+ #x8000)
(defconstant +s-iflnk+ #xa000)
(defconstant +s-ifsock+ #xc000)

(defconstant +s-isuid+ #o4000)
(defconstant +s-isgid+ #o2000)
(defconstant +s-isvtx+ #o1000)

(declaim (inline %euidaccess))
(sb-alien:define-alien-routine ("euidaccess" %euidaccess) sb-alien:int
  (pathname sb-alien:c-string)
  (mode sb-alien:int))

(declaim (inline %strcoll))
(sb-alien:define-alien-routine ("strcoll" %strcoll) sb-alien:int
  (s1 sb-alien:c-string)
  (s2 sb-alien:c-string))

;;; common.cl ends here
