(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :basenc.system)
    (defpackage :basenc.system
      (:use :common-lisp :asdf))))

(in-package :basenc.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :basenc-common
  :description "Shared basenc/base64/base32 implementation"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "common")
                             (src "api")
                             (src "cli-options")
                             (src "driver")
                             (src "main")))))

(defsystem :base64
  :description "Base64 encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc-common)
  :build-operation program-op
  :build-pathname "base64"
  :entry-point "basenc::main-base64"
  :components ())

(defsystem :base32
  :description "Base32 encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc-common)
  :build-operation program-op
  :build-pathname "base32"
  :entry-point "basenc::main-base32"
  :components ())

(defsystem :basenc
  :description "Basenc encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc-common)
  :build-operation program-op
  :build-pathname "basenc"
  :entry-point "basenc::main-basenc"
  :components ())
