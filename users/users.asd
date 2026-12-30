(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :users.system)
    (defpackage :users.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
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
  :depends-on ("conslib/common" "conslib/utmp")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "api")
                             (src "driver")))))

(defsystem :users/repl
  :description "users program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :users/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :users
  :description "users program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:users/repl))

(defsystem :users/cli
  :description "users program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:users/api "conslib/cli" "conslib/common" "conslib/utmp")
  :build-operation program-op
  :build-pathname "../bin/users"
  :entry-point "users.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")
                             (src "packages-cli")))))
