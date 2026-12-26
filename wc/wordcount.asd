(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :wordcount.system)
    (defpackage :wordcount.system
      (:use :common-lisp :asdf)))
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let* ((dir (make-pathname :directory (pathname-directory this-file)
                                 :name nil :type nil))
             (common (merge-pathnames
                      (make-pathname :directory '(:relative :up :up "conslib"))
                      dir))
             (char-classes (probe-file
                            (merge-pathnames
                             (make-pathname
                              :directory '(:relative :up :up "character-classes"))
                             dir))))
        (when char-classes
          (pushnew char-classes asdf:*central-registry* :test #'equal))
        (pushnew common asdf:*central-registry* :test #'equal)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-simd))

;; The AVX2 and AVX-512 kernels are compiled in when the SBCL that loads this
;; system supports them, and WC_NO_SIMD builds the portable version only.  The
;; features have names of their own, because SBCL warns about every #+AVX2 it
;; reads while :AVX2 is an internal feature that is missing from *FEATURES*.
;; Stock SBCL can have :AVX512 and still lack the mask operations that the
;; AVX-512 kernels use, so sb-simd is asked for one of them too.
#+sbcl
(progn
  (when (member :avx2 (symbol-value 'sb-impl:+internal-features+))
    (unless (uiop:getenv "WC_NO_SIMD")
      (pushnew :wc-avx2 *features*)))
  (when (and (member :avx512 (symbol-value 'sb-impl:+internal-features+))
             (find-symbol "M8.64-VALUE" "SB-SIMD-AVX512BW"))
    (unless (uiop:getenv "WC_NO_SIMD")
      (pushnew :wc-avx512 *features*))))

(in-package :wordcount.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

;; Without SIMD the fasls get names of their own.  ASDF only compares file
;; times, so it would otherwise load the fasls of the other kind of build.
(defmethod output-files :around ((operation compile-op) (component src))
  (multiple-value-bind (files translatedp) (call-next-method)
    (if (member :wc-avx2 *features*)
        (values files translatedp)
        (values (mapcar (lambda (file)
                          (make-pathname
                           :name (format nil "~a-generic" (pathname-name file))
                           :defaults file))
                        files)
                t))))

(defsystem :wordcount/api
  :description "Wordcount program (API)"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-simd"
               "character-classes"
               "conslib/common"
               "conslib/pool")
  :components ((:module "src"
                :serial t
                :components ((src "packages-api")
                             (src "common")
                             (src "swar")
                             (:module "kernels"
                              :serial t
                              :components ((src "common")
                                           (src "lines")
                                           (src "words")
                                           (src "chars")
                                           (src "lines-and-words")
                                           (src "lines-and-chars")
                                           (src "words-and-chars")
                                           (src "lines-words-and-chars")))
                             (src "dispatch")
                             (src "scheduler")
                             (src "api")
                             (src "wc-driver")))))

(defsystem :wordcount
  :description "Wordcount program"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :build-operation program-op
  :build-pathname "../bin/wc"
  :entry-point "wordcount::main"
  :depends-on (:wordcount/api
               "with-user-abort"
               "conslib/common" "conslib/cli")
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "cli-options")
                             (src "main")))))
