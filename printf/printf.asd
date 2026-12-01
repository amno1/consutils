(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :printf.system)
    (defpackage :printf.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :printf.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :printf/api
  :description "printf program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "consutils-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "numbers")
                             (src "float")
                             (src "api")
                             (src "driver")))))

(defsystem :printf
  :description "printf program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:printf/api "sb-posix" "consutils-common")
  :build-operation program-op
  :build-pathname "../bin/printf"
  :entry-point "printf::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "main")))))
