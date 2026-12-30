(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :nohup.system)
    (defpackage :nohup.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :nohup.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :nohup/api
  :description "nohup program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/spawn")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (src "api")))))

(defsystem :nohup/repl
  :description "nohup program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :nohup/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :nohup
  :description "nohup program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:nohup/repl))

(defsystem :nohup/cli
  :description "nohup program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:nohup/api "conslib/cli" "sb-posix" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/nohup"
  :entry-point "nohup.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
