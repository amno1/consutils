;;; repl.cl -- tee as Lisp functions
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

(in-package #:tee.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %tee-once (octets)
  "Return a source that gives the bytes of OCTETS."
  ;; The vector and its end are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rest octets))
    (lambda ()
      (when rest
        (values (shiftf rest nil) (length octets))))))

(defun %tee-source (input)
  "Return a function that gives the bytes of INPUT a piece at a time.  Each
call returns a vector and how much of it to use, or NIL when there are no
more."
  ;; Public Lisp API: the input is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (etypecase input
    (null (%tee-fd-source 0))
    (string (%tee-once (conslib.lisp:encode
                        input (conslib.lisp:text-format input))))
    (vector (%tee-once (coerce input '(simple-array (unsigned-byte 8) (*)))))
    (stream
     (if (subtypep (stream-element-type input) 'integer)
         (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
           (lambda ()
             (let ((n (read-sequence buffer input)))
               (when (plusp n)
                 (values buffer n)))))
         (let ((text (make-string 16384)))
           (lambda ()
             (let ((n (read-sequence text input)))
               (when (plusp n)
                 (let* ((part (subseq text 0 n))
                        (octets (conslib.lisp:encode
                                  part (conslib.lisp:text-format part))))
                   (values octets (length octets)))))))))))

(defun %tee-fd-source (fd)
  "Return a source reading the descriptor FD."
  ;; The descriptor is read into a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (lambda ()
      (loop
        (multiple-value-bind (n errno)
            (sb-sys:with-pinned-objects (buffer)
              (sb-unix:unix-read fd (sb-sys:vector-sap buffer) 65536))
          (cond ((and n (plusp n)) (return (values buffer n)))
                (n (return nil))
                ((/= errno sb-posix:eintr)
                 (error "tee: read error: ~a"
                        (conslib.common:strerror errno)))))))))

(defun %tee-open (paths append fail)
  "Return streams for those of PATHS that open, calling FAIL on the others.
Closes any already-opened streams if FAIL performs a non-local exit."
  ;; Public Lisp API: the paths are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((opened nil)
        (done nil))
    (unwind-protect
         (progn
           (dolist (path paths)
             (let ((out (handler-case
                            (open (if (stringp path)
                                      (sb-ext:parse-native-namestring path)
                                      path)
                                  :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists (if append :append :supersede)
                                  :if-does-not-exist :create)
                          (error (e) (funcall fail e) nil))))
               (when out (push out opened))))
           (setf done t)
           (nreverse opened))
      (unless done
        (mapc #'close opened)))))

(defun %tee-copy (source fd files fail)
  "Write what SOURCE gives to the descriptor FD and to the streams FILES."
  ;; Public Lisp API: the streams are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop
    (multiple-value-bind (octets end) (funcall source)
      (unless octets
        (return))
      (when fd
        (let ((errno (conslib.common:write-all fd octets 0 end)))
          (when errno
            (setf fd nil)
            (funcall fail (conslib.common:strerror errno)))))
      (dolist (file files)
        (when (open-stream-p file)
          (handler-case (progn (write-sequence octets file :end end)
                               (finish-output file))
            (error (e)
              (close file :abort t)
              (funcall fail e))))))))

(defun tee:tee (files &key input append ignore-interrupts output-error
                           (stream *standard-output*))
  "Copy INPUT (string, octet vector, stream, or fd 0 when NIL) to STREAM and
each file in FILES. Supports -a APPEND, -i IGNORE-INTERRUPTS, and
--output-error, whose exit modes signal an error at the first failure. Returns
T when everything was written."
  (declare (ignore ignore-interrupts))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((ok t)
        (mode nil)
        (outputs nil))
    (when output-error
      (multiple-value-bind (found err)
          (tee.api:match-output-error (string-downcase output-error))
        (when err (error "tee: ~a" err))
        (setf mode found)))
    (flet ((fail (problem)
             (setf ok nil)
             (when (member mode '(:exit :exit-nopipe))
               (error "tee: ~a" problem))))
      (conslib.io:call-with-output-fd
       stream
       (lambda (fd)
         (unwind-protect
              (progn
                (setf outputs
                      (%tee-open (conslib.lisp:ensure-list files)
                                 append #'fail))
                (%tee-copy (%tee-source input) fd outputs #'fail))
           (mapc #'close outputs)))))
    ok))

(defun tee:tee-string (input files &rest options)
  "Return what TEE writes for INPUT, and write it to FILES as well.

INPUT is a string or a vector of octets, and the result is of the same kind.
OPTIONS are the keyword arguments of TEE other than INPUT and STREAM."
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (declare (ignore path))
     (apply #'tee:tee files :input input :stream stream options))))

;;; repl.cl ends here
