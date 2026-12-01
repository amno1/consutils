(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :sleep.system)
    (defpackage :sleep.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :sleep.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :sleep/api
  :description "sleep program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "consutils-common" "consutils-duration")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "api")))))

(defsystem :sleep
  :description "sleep program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:sleep/api "sb-posix" "consutils-common" "consutils-duration")
  :build-operation program-op
  :build-pathname "../bin/sleep"
  :entry-point "sleep::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))
