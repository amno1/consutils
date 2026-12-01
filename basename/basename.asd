(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :basename.system)
    (defpackage :basename.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :basename.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :basename/api
  :description "Basename program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("consutils-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "api")
                             (src "basename-driver")))))

(defsystem :basename
  :description "Basename program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basename/api)
  :build-operation program-op
  :build-pathname "../bin/basename"
  :entry-point "basename::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "main")))))
