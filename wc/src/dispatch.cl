;; dispatch.cl
;; Copyright (C) 2026  Arthur Miller

;; Author: Arthur Miller <arthur.miller@live.com>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Kernel invocation macro and dispatch logic based on mask and character mode.

;;; Code:

(in-package :wordcount.api)

(declaim (optimize (speed 3) (safety 1)))

(defmacro kernel-call (base-name implementation &rest args)
  (let* ((name-string (symbol-name base-name))
         (avx2-fn
          (intern (concatenate 'string name-string "-AVX2")   :wordcount.api))
         (avx512-fn
          (intern (concatenate 'string name-string "-AVX512") :wordcount.api)))
    `(ecase ,implementation
       (:generic (,base-name ,@args))
       (:avx2    ,(if (find :wc-avx2 *features*)
                      `(,avx2-fn ,@args)
                      `(,base-name ,@args)))
       (:avx512  ,(cond
                    ((find :wc-avx512 *features*) `(,avx512-fn ,@args))
                    ((find :wc-avx2 *features*)   `(,avx2-fn ,@args))
                    (t                         `(,base-name ,@args)))))))

(defmacro %with-kernel-calls (&body body)
  "Run BODY with local macros that call the kernel named NAME.  They pass it the
arguments that are bound where this form is used."
  `(macrolet ((plain (name)
                `(kernel-call ,name implementation sap size))
              (worded (name)
                `(kernel-call ,name implementation sap size init-in-word
                              posixly-correct))
              (stateful (name)
                `(kernel-call ,name implementation sap size init-in-word
                              init-utf8-state posixly-correct))
              ;; For counts of lines or characters, but not of words.
              (by-chars (strict chars ascii)
                `(case char-mode
                   (:chars-strict
                    (kernel-call ,strict implementation sap size
                                 (logand init-utf8-state #x3FF)))
                   (:chars (plain ,chars))
                   (t (plain ,ascii))))
              (by-words (utf8 ascii)
                `(if utf8-words-p
                     (stateful ,utf8)
                     (worded ,ascii)))
              (by-both (strict utf8 ascii)
                `(case char-mode
                   (:chars-strict (stateful ,strict))
                   (:chars (stateful ,utf8))
                   (t (by-words ,utf8 ,ascii)))))
     ,@body))

(declaim (ftype (function * (values fixnum fixnum fixnum bit bit bit
                                    (unsigned-byte 24) &optional))
                dispatch-kernel))
(defun dispatch-kernel (implementation dispatch-mask char-mode sap size
                        init-in-word
                        &optional (init-utf8-state 0)
                                  (utf8-words-p nil)
                                  (posixly-correct nil))
  "Count the SIZE bytes at SAP with the kernel for what DISPATCH-MASK asks."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum size)
           (type bit init-in-word)
           (type (unsigned-byte 24) init-utf8-state)
           (type boolean utf8-words-p posixly-correct)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation))
  (multiple-value-bind (lc wc cc v4 v5 v6 v7)
      (%with-kernel-calls
        ;; The bits of the mask ask for characters, words and lines.
        (case dispatch-mask
          (0 nil)
          (7 (by-both count-lines-words-and-chars-utf8-strict
                      count-lines-words-and-chars-utf8
                      count-lines-words-and-chars-ascii))
          (1 (by-chars count-chars-utf8-strict count-chars-utf8
                       count-chars-ascii))
          (2 (by-words count-words-utf8 count-words-ascii))
          (3 (by-both count-words-and-chars-utf8-strict
                      count-words-and-chars-utf8
                      count-words-and-chars-ascii))
          (4 (plain count-lines-ascii))
          (5 (by-chars count-lines-and-chars-utf8-strict
                       count-lines-and-chars-utf8
                       count-lines-and-chars-ascii))
          (6 (by-words count-lines-and-words-utf8
                       count-lines-and-words-ascii))))
    ;; A kernel that counts words returns seven values, the others four.
    (if (logbitp 1 dispatch-mask)
        (values (the fixnum (or lc 0))
                (the fixnum (or wc 0))
                (the fixnum (or cc 0))
                (the bit (or v4 0))
                (the bit (or v5 0))
                (the bit (or v6 0))
                (the (unsigned-byte 24) (or v7 0)))
        (values (the fixnum (or lc 0))
                (the fixnum (or wc 0))
                (the fixnum (or cc 0))
                0 0 0
                (the (unsigned-byte 24) (or v4 0))))))

;; Where a function lies in memory changes its speed.  The build places these
;; first, so that changes elsewhere don't move them.  A change to one of them
;; can still move the ones after it, so the AVX kernels come last.
(defun code-order ()
  "Return the functions whose code should lie first in a saved program, in the
order it should lie in."
  (loop with kernels =
          '("COUNT-LINES-ASCII" "COUNT-CHARS-ASCII" "COUNT-WORDS-ASCII"
            "COUNT-LINES-AND-WORDS-ASCII" "COUNT-LINES-AND-CHARS-ASCII"
            "COUNT-WORDS-AND-CHARS-ASCII" "COUNT-LINES-WORDS-AND-CHARS-ASCII"
            "COUNT-CHARS-UTF8" "COUNT-CHARS-UTF8-STRICT" "COUNT-WORDS-UTF8"
            "COUNT-LINES-AND-WORDS-UTF8" "COUNT-LINES-AND-CHARS-UTF8"
            "COUNT-LINES-AND-CHARS-UTF8-STRICT" "COUNT-WORDS-AND-CHARS-UTF8"
            "COUNT-WORDS-AND-CHARS-UTF8-STRICT"
            "COUNT-LINES-WORDS-AND-CHARS-UTF8"
            "COUNT-LINES-WORDS-AND-CHARS-UTF8-STRICT")
        with runners =
          '("%SWAR-UTF8-GEN-W" "%SWAR-UTF8-GEN-LW" "%SWAR-UTF8-GEN-WC"
            "%SWAR-UTF8-GEN-LWC")
        for name in (append
                     runners
                     (loop for suffix in '("" "-AVX2" "-AVX512")
                           nconc (loop for kernel in kernels
                                       collect (format nil "~a~a"
                                                       kernel suffix)))
                     '("COUNT-LINES-512" "COUNT-WORDS-512"
                       "COUNT-LINES-AND-WORDS-512"))
        ;; A build without SIMD lacks some of them.
        for symbol = (find-symbol name :wordcount.api)
        when (and symbol (fboundp symbol))
          collect (fdefinition symbol)))

;;; dispatch.cl ends here
