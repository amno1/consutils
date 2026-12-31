;;;; consutils.asd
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
  (unless (find-package :consutils.system)
    (defpackage :consutils.system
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
                    "nice" "nl" "nohup" "nproc" "pathchk" "pinky" "printenv"
                    "printf" "pwd" "readlink" "runcon" "seq" "sleep"
                    "stat" "stdbuf" "stty" "tac" "tail" "tee" "timeout" "true"
                    "tty" "uname" "unlink" "uptime" "users" "wc" "who" "whoami"
                    "yes"))
        (let ((dir (merge-pathnames
                    (make-pathname :directory (list :relative subdir))
                    root)))
          (pushnew dir asdf:*central-registry* :test #'equal)))
      (let ((conslib (probe-file (merge-pathnames "../conslib/" root))))
        (when conslib
          (pushnew conslib asdf:*central-registry* :test #'equal)))
      (asdf:load-asd (merge-pathnames "wc/wordcount.asd" root)))))

(in-package :consutils.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :consutils
  :description "Single-binary multicall bundle of GNU-compatible consutils"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix"
               "conslib/common" "conslib/cli"
               "conslib/util"
               "conslib/terminal"
               "arch/cli"
               "basename/cli"
               "base32/cli"
               "base64/cli"
               "basenc/cli"
               "cat/cli"
               "chroot/cli"
               "cut/cli"
               "date/cli"
               "dirname/cli"
               "du/cli"
               "echo/cli"
               "env/cli"
               "expr/cli"
               "factor/cli"
               "false/cli"
               "groups/cli"
               "head/cli"
               "hostid/cli"
               "id/cli"
               "lbracket/cli"
               "link/cli"
               "logname/cli"
               "nice/cli"
               "nl/cli"
               "nohup/cli"
               "nproc/cli"
               "pathchk/cli"
               "pinky/cli"
               "printenv/cli"
               "printf/cli"
               "pwd/cli"
               "readlink/cli"
               "runcon/cli"
               "seq/cli"
               "sleep/cli"
               "stat/cli"
               "stdbuf/cli"
               "stty/cli"
               "tac/cli"
               "tail/cli"
               "tee/cli"
               "timeout/cli"
               "true/cli"
               "tty/cli"
               "uname/cli"
               "unlink/cli"
               "uptime/cli"
               "users/cli"
               "who/cli"
               "whoami/cli"
               "wordcount/cli"
               "yes/cli")
  :build-operation program-op
  :build-pathname "bin/consutils"
  :entry-point "consutils::main"
  :components ((:module "bundle/src"
                :serial t
                :components ((src "packages")
                             (src "main")))))
