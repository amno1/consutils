;;; api.cl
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

;;; What `tty' decides, without any output: whether standard input is a
;;; terminal and what it is called.

;;; Code:

(in-package :tty.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %ttyname-r))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("ttyname_r" %ttyname-r) sb-alien:int
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (buflen sb-alien:unsigned-long)))

(declaim (inline terminalp))
(defun terminalp (&optional (fd 0))
  "True if descriptor FD refers to a terminal."
  (= (%isatty fd) 1))

(defun %call-ttyname-r (fd buf-sap buflen)
  "Invoke ttyname_r and return (VALUES NAME ERRNO DONE)."
  (declare (type fixnum fd buflen)
           (type sb-sys:system-area-pointer buf-sap))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rc (%ttyname-r fd buf-sap buflen)))
    (if (zerop rc)
        (values (sb-alien:cast (sb-alien:sap-alien buf-sap (* sb-alien:char))
                               sb-alien:c-string)
                nil
                t)
        (values nil rc nil))))

(defun terminal-name (&optional (fd 0))
  "The file name of the terminal on descriptor FD.  Returns the name, or
   (VALUES NIL ERRNO) if there is none."
  (declare (type fixnum fd))
  ;; Alien buffer pointer and boxed errno integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((buf (array (sb-alien:unsigned 8) 256)))
    (multiple-value-bind (name err done)
        (%call-ttyname-r fd (sb-alien:alien-sap buf) 256)
      (when (or done (/= err sb-posix:erange))
        (return-from terminal-name (values name err)))))
  (loop for size of-type fixnum = 512 then (* size 2)
        while (<= size (* 1024 1024))
        do (let ((heap (make-array size :element-type '(unsigned-byte 8))))
             (multiple-value-bind (name err done)
                 (sb-sys:with-pinned-objects (heap)
                   (%call-ttyname-r fd (sb-sys:vector-sap heap) size))
               (when (or done (/= err sb-posix:erange))
                 (return-from terminal-name (values name err)))))
        finally (return (values nil sb-posix:erange))))

(defun tty-status (&key silent (fd 0))
  "What the program would do: returns (VALUES STATUS TEXT ERRNO).
   TEXT is what to print (NIL when SILENT).  STATUS is 0 for a terminal,
   1 when FD is not one, 4 when it is one but has no name (ERRNO says why)."
  (if silent
      (values (if (terminalp fd) 0 +exit-stdin-not-tty+) nil nil)
      (multiple-value-bind (name err) (terminal-name fd)
        (cond (name (values 0 name nil))
              ((terminalp fd) (values +exit-ttyname-failure+ nil err))
              (t (values +exit-stdin-not-tty+ "not a tty" nil))))))

;;; api.cl ends here
