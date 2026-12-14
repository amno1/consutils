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
       (:avx2    ,(if (find :avx2 *features*)
                      `(,avx2-fn ,@args)
                      `(,base-name ,@args)))
       (:avx512  ,(cond
                    ((find :avx512 *features*) `(,avx512-fn ,@args))
                    ((find :avx2 *features*)   `(,avx2-fn ,@args))
                    (t                         `(,base-name ,@args)))))))

(declaim (ftype (function * (values fixnum fixnum fixnum bit bit bit
                                    (unsigned-byte 24) &optional))
                dispatch-kernel))
(defun dispatch-kernel (implementation dispatch-mask char-mode sap size
                        init-in-word
                        &optional (init-utf8-state 0)
                                  (utf8-words-p nil)
                                  (posixly-correct nil))
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum size)
           (type bit init-in-word)
           (type (unsigned-byte 24) init-utf8-state)
           (type boolean utf8-words-p posixly-correct)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation))
  (multiple-value-bind (lc wc cc v4 v5 v6 v7)
      (case dispatch-mask
        (0 nil)
        (7
         (case char-mode
           (:chars-strict (kernel-call count-lines-words-and-chars-utf8-strict
                                       implementation sap size init-in-word
                                       init-utf8-state posixly-correct))
           (:chars        (kernel-call count-lines-words-and-chars-utf8
                                       implementation sap size init-in-word
                                       init-utf8-state posixly-correct))
           (t             (if utf8-words-p
                              (kernel-call count-lines-words-and-chars-utf8
                                           implementation sap size init-in-word
                                           init-utf8-state posixly-correct)
                              (kernel-call count-lines-words-and-chars-ascii
                                           implementation sap size
                                           init-in-word)))))
        (1
         (case char-mode
           (:chars-strict (kernel-call count-chars-utf8-strict implementation
                                       sap size (logand init-utf8-state #x3FF)))
           (:chars
            (kernel-call count-chars-utf8 implementation sap size))
           (t
            (kernel-call count-chars-ascii implementation sap size))))
        (2
         (if utf8-words-p
             (kernel-call count-words-utf8 implementation sap size init-in-word
                          init-utf8-state posixly-correct)
             (kernel-call count-words-ascii implementation sap size
                          init-in-word)))
        (3
         (case char-mode
           (:chars-strict (kernel-call count-words-and-chars-utf8-strict
                                       implementation sap size init-in-word
                                       init-utf8-state posixly-correct))
           (:chars        (kernel-call count-words-and-chars-utf8 implementation
                                       sap size init-in-word init-utf8-state
                                       posixly-correct))
           (t             (if utf8-words-p
                              (kernel-call count-words-and-chars-utf8
                                           implementation sap size init-in-word
                                           init-utf8-state posixly-correct)
                              (kernel-call count-words-and-chars-ascii
                                           implementation sap size
                                           init-in-word)))))
        (4
         (kernel-call count-lines-ascii implementation sap size))
        (5
         (case char-mode
           (:chars-strict (kernel-call count-lines-and-chars-utf8-strict
                                       implementation sap size
                                       (logand init-utf8-state #x3FF)))
           (:chars
            (kernel-call count-lines-and-chars-utf8 implementation sap size))
           (t
            (kernel-call count-lines-and-chars-ascii implementation sap size))))
        (6
         (if utf8-words-p
             (kernel-call count-lines-and-words-utf8 implementation sap size
                          init-in-word init-utf8-state posixly-correct)
             (kernel-call count-lines-and-words-ascii implementation sap size
                          init-in-word))))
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

;;; dispatch.cl ends here
