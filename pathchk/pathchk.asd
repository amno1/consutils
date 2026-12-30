(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :pathchk.system)
    (defpackage :pathchk.system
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

(in-package :pathchk.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :pathchk/api
  :description "pathchk program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "character-classes" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (src "api")))))

(defsystem :pathchk/repl
  :description "pathchk program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :pathchk/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :pathchk
  :description "pathchk program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:pathchk/repl))

(defsystem :pathchk/cli
  :description "pathchk program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:pathchk/api "conslib/cli" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/pathchk"
  :entry-point "pathchk.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "driver")
                             (src "main")
                             (src "packages-cli")))))
