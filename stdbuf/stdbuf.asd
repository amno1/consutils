(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :stdbuf.system)
    (defpackage :stdbuf.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :stdbuf.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :stdbuf/api
  :description "stdbuf program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/spawn" "conslib/util")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (src "api")))))

(defsystem :stdbuf/repl
  :description "stdbuf program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :stdbuf/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :stdbuf
  :description "stdbuf program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:stdbuf/repl))

(defsystem :stdbuf/cli
  :description "stdbuf program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:stdbuf/api "conslib/cli" "sb-posix" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/stdbuf"
  :entry-point "stdbuf.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
