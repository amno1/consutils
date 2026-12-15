(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :readlink.system)
    (defpackage :readlink.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :readlink.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :readlink/api
  :description "readlink program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "api")))))

(defsystem :readlink
  :description "readlink program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:readlink/api "conslib-common" "conslib-cli")
  :build-operation program-op
  :build-pathname "../bin/readlink"
  :entry-point "readlink::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))
