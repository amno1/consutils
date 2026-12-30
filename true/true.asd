(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :true.system)
    (defpackage :true.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :true.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

;;; Pure API layer.
(defsystem :true/api
  :description "True/false programmatic API"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "api")))))

(defsystem :true/repl
  :description "true program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:true/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :true
  :description "true program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:true/repl))

;;; Shared CLI layer; both binaries depend on this.
(defsystem :true/common
  :description "Shared true/false CLI implementation"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:true/api "conslib/common" "conslib/cli")
  :components ((:module "src"
                :serial t
                :components ((src "driver")
                             (src "main")
                             (src "packages-cli")))))

;;; The `true' binary.
(defsystem :true/cli
  :description "True program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:true/common)
  :build-operation program-op
  :build-pathname "../bin/true"
  :entry-point "true.cli::main-true"
  :components ())
;;; The `false' binary.
(defsystem :true/false
  :description "False program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:true/common)
  :build-operation program-op
  :build-pathname "../bin/false"
  :entry-point "true.cli::main-false"
  :components ())
