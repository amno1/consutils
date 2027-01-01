(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-simd))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :cut.system)
    (defpackage :cut.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :name nil :type nil :defaults this-file))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir))
             (siblings (loop for name in '("cons-re" "character-classes")
                             for found = (probe-file
                                          (merge-pathnames
                                           (make-pathname
                                            :directory
                                            `(:relative :up :up ,name))
                                           dir))
                             when found collect found)))
        (dolist (sibling siblings)
          (pushnew sibling asdf:*central-registry* :test #'equal))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :cut.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :cut/api
  :description "cut program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "sb-simd" "cons-re" "conslib/common"
               "conslib/io" "conslib/pool")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (src "ranges")
                             (src "plan")
                             (src "masks")
                             (src "walk")
                             (src "scheduler")
                             (src "api")
                             (src "record")))))

(defsystem :cut/repl
  :description "cut program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :cut/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :cut
  :description "cut program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:cut/repl))

(defsystem :cut/cli
  :description "cut program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:cut/api "conslib/cli" "sb-posix" "conslib/common"
               "conslib/util")
  :build-operation program-op
  :build-pathname "../bin/cut"
  :entry-point "cut.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
