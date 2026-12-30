;;; repl.cl -- seq as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:seq.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun seq:seq (last-or-args &key first increment format equal-width
                                  (separator (string #\Newline))
                                  (stream *standard-output*))
  "Print numbers from FIRST to LAST in steps of INCREMENT to STREAM.
LAST-OR-ARGS may be LAST (number or string) or a list (FIRST LAST) or
(FIRST INCREMENT LAST). Returns T."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((seq.api:*exit-on-error* nil)
         (seq.api:*out-stream* stream)
         (args
          (cond ((listp last-or-args) (mapcar #'princ-to-string last-or-args))
                (increment (list (princ-to-string (or first 1))
                                 (princ-to-string increment)
                                 (princ-to-string last-or-args)))
                (first (list (princ-to-string first)
                             (princ-to-string last-or-args)))
                (t (list (princ-to-string last-or-args)))))
         (nargs (length args)))
    (multiple-value-bind (first-str step-str last-str)
        (case nargs
          (1 (values "1" "1" (first args)))
          (2 (values (first args) "1" (second args)))
          (3 (values (first args) (second args) (third args)))
          (t (error "seq: expected 1..3 operands, got ~d" nargs)))
      (let* ((fmt (when format (seq.api:validate-format format)))
             (first-op (seq.api:scan-arg first-str))
             (step-op (seq.api:scan-arg step-str))
             (last-op (seq.api:scan-arg last-str)))
        (when (zerop (seq.api:seq-operand-value step-op))
          (error "seq: invalid zero increment value: ~s" step-str))
        (cond
          ((and (null fmt)
                (not equal-width)
                (string= step-str "1")
                (seq.api:all-digits-p first-str)
                (or (string-equal last-str "inf")
                    (seq.api:all-digits-p last-str))
                (= (length separator) 1)
                (< (char-code (char separator 0)) 128))
           (seq.api:seq-fast first-str last-str 1
                             (char-code (char separator 0))))
          (t
           (seq.api:print-numbers first-op step-op last-op
                                  fmt equal-width separator)))))
    t))

(defun seq:seq-string (last-or-args &rest options)
  "Return what SEQ writes for LAST-OR-ARGS, as a string.

OPTIONS are the keyword arguments of SEQ other than STREAM."
  (with-output-to-string (out)
    (apply #'seq:seq last-or-args :stream out options)))

;;; repl.cl ends here
