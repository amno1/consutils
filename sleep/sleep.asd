(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :sleep.system)
    (defpackage :sleep.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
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
  :depends-on ("sb-posix" "conslib/common" "conslib/duration")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")))))

(defsystem :sleep/repl
  :description "sleep program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :sleep/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :sleep
  :description "sleep program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:sleep/repl))

(defsystem :sleep/cli
  :description "sleep program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:sleep/api "conslib/cli" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/sleep"
  :entry-point "sleep.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
