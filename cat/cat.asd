(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (require :sb-simd))

;; The AVX2 and AVX-512 kernels are compiled in when the SBCL that loads this
;; system supports them (sb-impl:+internal-features+ lists :AVX512 only
;; in a build with the AVX-512 backend); CAT_NO_SIMD=1 at build time
;; builds the portable version only.  Whether the CPU running the
;; program can execute them is checked again when it starts.
#+sbcl
(let ((no-simd (uiop:getenv "CAT_NO_SIMD")))
  (unless (and no-simd (plusp (length no-simd)))
    (when (member :avx2 (symbol-value 'sb-impl:+internal-features+))
      (pushnew :cat-avx2 *features*))
    (when (and (member :avx512 (symbol-value 'sb-impl:+internal-features+))
               (find-symbol "M8.64-VALUE" "SB-SIMD-AVX512BW"))
      (pushnew :cat-avx512 *features*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :cat.system)
    (defpackage :cat.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir)))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(in-package :cat.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

;; Without SIMD the fasls get names of their own.  ASDF only compares file
;; times, so it would otherwise load the fasls of the other kind of build.
(defmethod output-files :around ((operation compile-op) (component src))
  (multiple-value-bind (files translatedp) (call-next-method)
    (if (member :cat-avx2 *features*)
        (values files translatedp)
        (values (mapcar (lambda (file)
                          (make-pathname
                           :name (format nil "~a-generic" (pathname-name file))
                           :defaults file))
                        files)
                t))))

(defsystem :cat/api
  :description "cat program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "sb-simd" "conslib/pool" "conslib/common"
                          "conslib/io")
  :components ((:module "src"
                :serial t
                :components ((src "packages-private")
                             (src "common")
                             (:module "kernels"
                              :serial t
                              :components ((src "format")))
                             (src "api")
                             (src "stream")
                             (src "scheduler")
                             (src "driver")))))

(defsystem :cat/repl
  :description "cat program, as a function; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "conslib/lisp" :cat/api)
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "repl")))))

(defsystem :cat
  :description "cat program, as a library; no command line"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:cat/repl))

(defsystem :cat/cli
  :description "cat program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on (:cat/api "conslib/cli" "conslib/common")
  :build-operation program-op
  :build-pathname "../bin/cat"
  :entry-point "cat.cli::main"
  :components ((:module "src"
                :serial t
                :components ((src "cli-options")
                             (src "main")
                             (src "packages-cli")))))
