(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :dirname.system)
    (defpackage :dirname.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :dirname.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :dirname/api
  :description "Dirname program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "api")
                             (src "dirname-driver")))))

(defsystem :dirname
  :description "Dirname program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:dirname/api "conslib-common" "conslib-cli")
  :build-operation program-op
  :build-pathname "../bin/dirname"
  :entry-point "dirname::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "main")))))
