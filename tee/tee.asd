(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :tee.system)
    (defpackage :tee.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :tee.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :tee/api
  :description "tee program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/pool" "conslib/common" "conslib/io")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "api")
                             (src "copy")))))

(defsystem :tee
  :description "tee program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:tee/api "sb-posix" "conslib/common" "conslib/cli")
  :build-operation program-op
  :build-pathname "../bin/tee"
  :entry-point "tee::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))
