(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (require :sb-simd))

;; Same scheme as wordcount.asd: the SIMD kernels are chosen when the
;; system is built.  :AVX512VBMI is the instruction set the base64
;; encoder needs (VPERMB + VPMULTISHIFTQB), a subset of what :AVX512
;; alone guarantees, so it is detected separately.  BASENC_NO_SIMD=1
;; builds the portable version.
#+sbcl
(unless (uiop:getenv "BASENC_NO_SIMD")
  (when (member :avx512 (symbol-value 'sb-impl:+internal-features+))
    (when (funcall (intern "AVX512VBMI-SUPPORTED-P" "SB-SIMD-INTERNALS"))
      (pushnew :avx512vbmi *features*))
    (when (funcall (intern "AVX512DQ-SUPPORTED-P" "SB-SIMD-INTERNALS"))
      (pushnew :avx512dq *features*))
    (when (funcall (intern "AVX512IFMA-SUPPORTED-P" "SB-SIMD-INTERNALS"))
      (pushnew :avx512ifma *features*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :basenc.system)
    (defpackage :basenc.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up "common"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :basenc.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :basenc/api
  :description "Shared basenc/base64/base32 implementation (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "sb-simd" "consutils-common"
               "consutils-io")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (:module "kernels"
                              :serial t
                              :components ((src "common")
                                           (src "base64-encode")
                                           (src "base32-encode")
                                           (src "wrap")
                                           (src "base64-lines")
                                           (src "base64-decode")
                                           (src "base32-decode")
                                           (src "base16-encode")
                                           (src "base16-decode")
                                           (src "base2-encode")
                                           (src "base2-decode")
                                           (src "z85-encode")
                                           (src "z85-decode")))
                             (src "mpn")
                             (src "mpn-ntt")
                             (src "mpn-div")
                             (src "base58")
                             (src "dispatch")
                             (src "decode")
                             (src "api")
                             (src "driver")))))

(defsystem :basenc-common
  :description "Shared basenc/base64/base32 CLI and API"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc/api "consutils-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "packages-applets")
                             (src "cli-options")
                             (src "main")))))

(defsystem :base64
  :description "Base64 encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc-common)
  :build-operation program-op
  :build-pathname "../bin/base64"
  :entry-point "base64::main"
  :components ((:module "src"
                :components ((src "main-base64")))))

(defsystem :base32
  :description "Base32 encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc-common)
  :build-operation program-op
  :build-pathname "../bin/base32"
  :entry-point "base32::main"
  :components ((:module "src"
                :components ((src "main-base32")))))

(defsystem :basenc
  :description "Basenc encode/decode program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc-common)
  :build-operation program-op
  :build-pathname "../bin/basenc"
  :entry-point "basenc::main"
  :components ((:module "src"
                :components ((src "main-basenc")))))
