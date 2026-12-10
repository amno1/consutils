;;; packages-api.cl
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

(in-package #:cl-user)

(defpackage #:yes.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:fd-mode
   #:mode-type-p
   #:+s-ififo+
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings)
  (:import-from #:consutils.io
   #:+page-size+
   #:+splice-f-move+
   #:+splice-f-gift+
   #:%splice
   #:%free
   #:alloc-pages
   #:full-write
   #:repeat-pattern
   #:set-pipe-size)
  (:export
   #:build-yes-pattern
   #:build-filled-buffer
   #:write-forever))

;;; packages-api.cl ends here
