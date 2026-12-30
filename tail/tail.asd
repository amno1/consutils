;;;; tail.asd -- systems of the tail program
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
  (require :sb-simd)
  (unless (find-package :tail.system)
    (defpackage :tail.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let ((dir (make-pathname :name nil :type nil :defaults this-file)))
        (dolist (name '("conslib" "cons-re" "character-classes"
                        "sb-notify"))
          (let ((sibling (merge-pathnames
                          (make-pathname :directory
                                         (list :relative :up :up name))
                          dir)))
            (when (probe-file sibling)
              (pushnew sibling asdf:*central-registry* :test #'equal))))))))

(in-package :tail.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :tail/api
  :description "tail program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/io" "conslib/util"
               "conslib/lastn")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "api")))))

(defsystem :tail/repl
  :description "tail program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :tail/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :tail
  :description "tail program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:tail/repl))

(defsystem :tail/cli
  :description "tail program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:tail/api "conslib/cli" "sb-posix" "conslib/common"
               "conslib/duration" "conslib/filesystems" "conslib/util"
               "sb-notify")
  :build-operation program-op
  :build-pathname "../bin/tail"
  :entry-point "tail.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "common")
                             (src "cli-options")
                             (src "files")
                             (src "follow")
                             (src "inotify")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
