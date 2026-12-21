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
                :components ((src "packages-api")
                             (src "common")
                             (src "ranges")
                             (src "plan")
                             (src "masks")
                             (src "walk")
                             (src "scheduler")
                             (src "api")))))

(defsystem :cut
  :description "cut program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:cut/api "sb-posix" "conslib/common" "conslib/cli")
  :build-operation program-op
  :build-pathname "../bin/cut"
  :entry-point "cut::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))
