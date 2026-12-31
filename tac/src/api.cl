;;; api.cl -- write a file with its records in reverse order, for tac
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; A REVERSER holds the settings of tac.  Call START-REVERSING first, then
;;; REVERSE-FD once for each input, FINISH-REVERSING to write what is left,
;;; and STOP-REVERSING at the end.
;;;
;;; A regular file is mapped into memory and gone through from its end.
;;; Anything else is first copied to a temporary file, as GNU tac does.

;;; Code:

(in-package #:tac.api)

(declaim (optimize (speed 3) (safety 1)))

;; The number of bytes that are searched for separators in one call.
(defconstant +batch+ 4096)
;; GNU tac reads files in pieces of this size, from the end.
(defconstant +gnu-read-size+ 8192)

;; The constructor and accessors box the raw words.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (reverser (:copier nil))
    "Settings and current state of one run of tac."
    ;; The bytes between records.  It is not used if REGEXP is set.
    (separator (make-array 1 :element-type '(unsigned-byte 8)
                             :initial-element 10)
     :type octets)
    ;; True if a separator belongs to the record after it.
    (before nil :type boolean)
    (regexp nil)
    ;; True if REGEXP can only match where a line starts.
    (line-start nil :type boolean)
    ;; The slots below change while tac runs.
    (registers nil)
    (positions (make-array +batch+ :element-type '(unsigned-byte 32))
     :type (simple-array (unsigned-byte 32) (*)))
    (out nil)))


;;; Records

;; A pattern that begins with ^ can only match where a line starts, unless it
;; has an alternative.
(defun %line-anchored-p (pattern)
  "Return true if PATTERN can only match at the start of a line."
  (declare (type octets pattern))
  ;; The result of SEARCH is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (plusp (length pattern))
       (= (aref pattern 0) 94)                          ; ^
       (not (search #(92 124) pattern))))               ; \|

;; An empty separator means a NUL byte, as in GNU tac.
(defun make-string-reverser (separator before)
  "Return a reverser that splits at a string of bytes.

SEPARATOR  holds the bytes between records.  If it is empty, a NUL byte is used.
BEFORE     is true if a separator belongs to the record after it."
  (declare (type octets separator))
  ;; The constructor boxes its arguments.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (make-reverser :before (and before t)
                 :separator (if (zerop (length separator))
                                (make-array 1 :element-type '(unsigned-byte 8)
                                              :initial-element 0)
                                separator)))

(defun make-regexp-reverser (pattern utf8 before)
  "Return a reverser that splits at the matches of a regexp.

PATTERN  holds the bytes of a regular expression in the Emacs syntax.
UTF8     is true if the pattern and the input are UTF-8.
BEFORE   is true if a match belongs to the record after it."
  (declare (type octets pattern))
  ;; The constructor boxes its arguments.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (make-reverser :before (and before t)
                 :line-start (and (%line-anchored-p pattern) t)
                 :regexp (compile-regexp pattern :dialect :emacs :utf8 utf8
                                                 :multiline t :longest t)))
