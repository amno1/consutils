(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :tty.system)
    (defpackage :tty.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :tty.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :tty/api
  :description "tty program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (src "api")))))

(defsystem :tty/repl
  :description "tty program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :tty/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :tty
  :description "tty program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:tty/repl))

(defsystem :tty/cli
  :description "tty program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:tty/api "conslib/cli" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/tty"
  :entry-point "tty.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
