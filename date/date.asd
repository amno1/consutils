(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :date.system)
    (defpackage :date.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :date.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :date/api
  :description "date program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/time" "character-classes")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (src "api")))))

(defsystem :date/repl
  :description "date program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :date/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :date
  :description "date program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:date/repl))

(defsystem :date/cli
  :description "date program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:date/api "conslib/cli" "sb-posix" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/date"
  :entry-point "date.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
