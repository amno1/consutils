(defpackage :base64.system
  (:use :common-lisp :asdf))

(in-package :base64.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :base64
  :description "base64 program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc))

(defsystem :base64/cli
  :description "base64 program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:base64 :basenc/common)
  :build-operation program-op
  :build-pathname "../bin/base64"
  :entry-point "base64.cli::main"
  :components ((:module "src"
                :components ((src "main-base64")))))
