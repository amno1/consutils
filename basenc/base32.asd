(defpackage :base32.system
  (:use :common-lisp :asdf))

(in-package :base32.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :base32
  :description "base32 program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc))

(defsystem :base32/cli
  :description "base32 program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:base32 :basenc/common)
  :build-operation program-op
  :build-pathname "../bin/base32"
  :entry-point "base32.cli::main"
  :components ((:module "src"
                :components ((src "main-base32")))))
