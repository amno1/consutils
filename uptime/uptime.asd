(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :uptime.system)
    (defpackage :uptime.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :uptime.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :uptime/api
  :description "Uptime program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/utmp")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "api")
                             (src "driver")))))

(defsystem :uptime/repl
  :description "uptime program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :uptime/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :uptime
  :description "uptime program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:uptime/repl))

(defsystem :uptime/cli
  :description "uptime program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:uptime/api "conslib/cli" "conslib/common" "conslib/utmp")
  :build-operation program-op
  :build-pathname "../bin/uptime"
  :entry-point "uptime.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")
                             (src "packages-cli")))))
