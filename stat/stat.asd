(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :stat.system)
    (defpackage :stat.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir))
             (cc-asd (probe-file
                      (merge-pathnames
                       (make-pathname
                        :directory '(:relative :up :up "character-classes")
                        :name "character-classes" :type "asd")
                       dir))))
        (pushnew common asdf:*central-registry* :test #'equal)
        (when cc-asd
          (pushnew (make-pathname :directory (pathname-directory cc-asd)
                                  :name nil :type nil)
                   asdf:*central-registry* :test #'equal))))))

(in-package :stat.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :stat/api
  :description "stat program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "character-classes" "conslib/common"
               "conslib/selinux" "conslib/util" "conslib/filesystems")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "printf")
                             (src "api")))))

(defsystem :stat
  :description "stat program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:stat/api "conslib/common" "conslib/cli" "conslib/selinux")
  :build-operation program-op
  :build-pathname "../bin/stat"
  :entry-point "stat::main"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))
