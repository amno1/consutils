(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :basename.system)
    (defpackage :basename.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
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
  :depends-on ("conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "api")
                             (src "basename-driver")))))

(defsystem :basename/repl
  :description "basename program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :basename/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :basename
  :description "basename program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basename/repl))

(defsystem :basename/cli
  :description "basename program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basename/api "conslib/cli")
  :build-operation program-op
  :build-pathname "../bin/basename"
  :entry-point "basename.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")
                             (src "packages-cli")))))
