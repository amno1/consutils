(defpackage :base64.system
  (:use :common-lisp :asdf))

(in-package :base64.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :base64
  :description "Base64 encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc/common)
  :build-operation program-op
  :build-pathname "../bin/base64"
  :entry-point "base64::main"
  :components ((:module "src"
                :components ((src "main-base64")))))
