(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :who.system)
    (defpackage :who.system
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

(in-package :who.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :who/api
  :description "Who program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "character-classes" "conslib/common" "conslib/utmp")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "api")
                             (src "format")
                             (src "driver")))))

(defsystem :who/repl
  :description "who program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :who/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :who
  :description "who program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:who/repl))

(defsystem :who/cli
  :description "who program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:who/api "conslib/cli" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/who"
  :entry-point "who.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")
                             (src "packages-cli")))))
