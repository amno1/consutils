(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :pwd.system)
    (defpackage :pwd.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :pwd.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :pwd/api
  :description "Pwd program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("consutils-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "api")
                             (src "pwd-driver")))))

(defsystem :pwd
  :description "Pwd program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:pwd/api "consutils-common")
  :build-operation program-op
  :build-pathname "../bin/pwd"
  :entry-point "pwd::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "main")))))
