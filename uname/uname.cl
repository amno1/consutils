(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :uname.system)
    (defpackage :uname.system
      (:use :common-lisp :asdf))))

(in-package :uname.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :uname
  :description "Uname program (also serves as arch when invoked
under that name)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :build-operation program-op
  :build-pathname "uname"
  :entry-point "uname::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "common")
                             (src "api")
                             (src "uname-driver")
                             (src "cli-options")
                             (src "main")))))
