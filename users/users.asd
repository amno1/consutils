(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :users.system)
    (defpackage :users.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :users.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :users/api
  :description "Users program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("consutils-common" "consutils-utmp")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "api")
                             (src "driver")))))

(defsystem :users
  :description "Users program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:users/api "consutils-common")
  :build-operation program-op
  :build-pathname "../bin/users"
  :entry-point "users::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "main")))))
