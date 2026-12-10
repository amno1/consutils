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

(defpackage #:nohup.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:cstring
   #:errno
   #:with-cstrings
   #:clear-errno
   #:%isatty
   #:%open
   #:%dup2
   #:%close
   #:%signal
   #:%getenv
   #:quoteaf-arg
   #:diag
   #:diag-errno
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:spawn-process
   #:wait-process
   #:+spawn-ignore-sighup+
   #:+spawn-reset-signals+
   #:+spawn-open-devnull+
   #:+spawn-open-nohup+
   #:+spawn-nohup-dup-stdout+
   #:+spawn-nohup-dup-stderr+)
  (:export
   #:fd-reopen
   #:open-nohup-out
   #:exec-command
   #:spawn-nohup))

;;; packages-api.cl ends here
