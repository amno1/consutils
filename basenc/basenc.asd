(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (require :sb-simd))

;; Same scheme as wordcount.asd: the SIMD kernels are chosen when the
;; system is built.  :AVX512VBMI is the instruction set the base64
;; encoder needs (VPERMB + VPMULTISHIFTQB), a subset of what :AVX512
;; alone guarantees, so it is detected separately.  BASENC_NO_SIMD=1
;; builds the portable version.  Stock SBCL can have :AVX512 and still lack
;; what the kernels use, so sb-simd is asked for one of the mask operations.
#+sbcl
(unless (uiop:getenv "BASENC_NO_SIMD")
  (when (and (member :avx512 (symbol-value 'sb-impl:+internal-features+))
             (find-symbol "M8.64-VALUE" "SB-SIMD-AVX512BW"))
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
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :basenc.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

;; Without SIMD the fasls get names of their own.  ASDF only compares file
;; times, so it would otherwise load the fasls of the other kind of build.
(defmethod output-files :around ((operation compile-op) (component src))
  (multiple-value-bind (files translatedp) (call-next-method)
    (if (intersection '(:avx512vbmi :avx512dq :avx512ifma) *features*)
        (values files translatedp)
        (values (mapcar (lambda (file)
                          (make-pathname
                           :name (format nil "~a-generic" (pathname-name file))
                           :defaults file))
                        files)
                t))))

(defsystem :basenc/api
  :description "Shared basenc/base64/base32 implementation (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "sb-simd" "conslib/common"
               "conslib/io")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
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

(defsystem :basenc/repl
  :description "basenc, base64 and base32 as functions"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :basenc/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :basenc
  :description "basenc program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc/repl))

(defsystem :basenc/common
  :description "Shared basenc/base64/base32 command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc/api "conslib/common" "conslib/cli")
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")
                             (src "packages-cli")))))

(defsystem :basenc/cli
  :description "basenc program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:basenc/common)
  :build-operation program-op
  :build-pathname "../bin/basenc"
  :entry-point "basenc.cli::main"
  :components ((:module "src"
                :components ((src "main-basenc")))))
