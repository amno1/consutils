;;; packages-private.cl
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

(defpackage #:lbracket.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:whitespace-char-p)
  (:import-from #:conslib.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:clear-errno
   #:quote-arg
   #:%geteuid
   #:%euidaccess
   #:%strcoll
   #:with-file-status
   #:file-type-p
   #:st-dev
   #:st-ino
   #:st-mode
   #:st-uid
   #:st-gid
   #:st-size
   #:st-atime-sec
   #:st-atime-nsec
   #:st-mtime-sec
   #:st-mtime-nsec
   #:+s-ifmt+
   #:+s-ififo+
   #:+s-ifchr+
   #:+s-ifdir+
   #:+s-ifblk+
   #:+s-ifreg+
   #:+s-iflnk+
   #:+s-ifsock+
   #:diag
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:+int-max+)
  (:import-from #:conslib.terminal
   #:isattyp)
  (:export
   #:+exit-true+
   #:+exit-false+
   #:+exit-failure+
   #:eval-test-args
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; The package LBRACKET.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:lbracket.driver
  (:use #:cl #:lbracket.api)
  (:import-from #:conslib.common
   #:cstr
   #:cstring
   #:*program-name*
   #:diag
   #:*help-header*
   #:define-main
   #:quote-arg
   #:print-version-info
   #:with-help-and-version
   #:use-byte-output
   #:%setlocale
   #:+lc-all+
   #:maybe-exit))

;;; packages-private.cl ends here
