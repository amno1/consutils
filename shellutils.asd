;;;; shellutils.asd
;;;; Copyright (C) 2026  Arthur Miller

;;;; This program is free software; you can redistribute it and/or modify
;;;; it under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation, either version 3 of the License, or
;;;; (at your option) any later version.
;;;;
;;;; This program is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :shellutils.system)
    (defpackage :shellutils.system
      (:use :common-lisp :asdf)))
  (let* ((this-file (or *load-truename* *compile-file-truename*))
         (root (when this-file
                 (make-pathname :directory (pathname-directory this-file)
                                :name nil :type nil))))
    (when root
      (dolist
          (subdir '("arch" "basename" "basenc" "cat" "chroot" "cut" "date"
                    "dirname" "du" "echo" "env" "expr" "factor" "false"
                    "groups" "head" "hostid" "id" "lbracket" "link" "logname"
                    "nice" "nohup" "nproc" "pathchk" "pinky" "printenv"
                    "printf" "pwd" "readlink" "runcon" "seq" "sleep"
                    "stat" "stdbuf" "stty" "tail" "tee" "timeout" "true" "tty"
                    "uname" "unlink" "uptime" "users" "wc" "who" "whoami"
                    "yes"))
        (let ((dir (merge-pathnames
                    (make-pathname :directory (list :relative subdir))
                    root)))
          (pushnew dir asdf:*central-registry* :test #'equal)))
      (let ((conslib (probe-file (merge-pathnames "../conslib/" root))))
        (when conslib
          (pushnew conslib asdf:*central-registry* :test #'equal)))
      (asdf:load-asd (merge-pathnames "basenc/basenc.asd" root))
      (asdf:load-asd (merge-pathnames "wc/wordcount.asd" root)))))

(in-package :shellutils.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :shellutils
  :description "Programmatic Common Lisp API for GNU-compatible shellutils"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix"
               "conslib/io"
               "conslib/terminal"
               "arch/api"
               "basename/api"
               "basenc/api"
               "cat/api"
               "chroot/api"
               "cut/api"
               "date/api"
               "dirname/api"
               "du/api"
               "echo/api"
               "env/api"
               "expr/api"
               "factor/api"
               "false/api"
               "groups/api"
               "head/api"
               "hostid/api"
               "id/api"
               "lbracket/api"
               "link/api"
               "logname/api"
               "nice/api"
               "nohup/api"
               "nproc/api"
               "pathchk/api"
               "pinky/api"
               "printenv/api"
               "printf/api"
               "pwd/api"
               "readlink/api"
               "runcon/api"
               "seq/api"
               "sleep/api"
               "stat/api"
               "stdbuf/api"
               "stty/api"
               "tail/api"
               "tee/api"
               "timeout/api"
               "true/api"
               "tty/api"
               "uname/api"
               "unlink/api"
               "uptime/api"
               "users/api"
               "wordcount/api"
               "who/api"
               "whoami/api"
               "yes/api")
  :components ((:module "shellutils/src"
                :serial t
                :components ((src "packages")
                             (src "streams")
                             (src "shellutils")))))
