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

(defpackage #:readlink.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:split-string
   #:errno
   #:clear-errno
   #:cstr
   #:to-octets
   #:byte-string
   #:*quoting-styles*
   #:match-quoting-style
   #:quote-string
   #:name-external-format
   #:system-octets
   #:system-string
   #:string-bytes
   #:st-dev
   #:st-ino
   #:st-mode
   #:+s-ifmt+
   #:+s-ifdir+)
  (:export
   ;; Re-exported for shellutils callers.
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:canonicalize-mode
   #:read-symlink
   #:canonicalize-path
   #:+can-existing+
   #:+can-all-but-last+
   #:+can-missing+))

;;; packages-api.cl ends here
