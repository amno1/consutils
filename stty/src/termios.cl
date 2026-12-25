;;; termios.cl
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

;;; The glibc struct termios, kept as its octets: allocation, field accessors,
;;; reading, writing and line speeds.  Nothing here knows about stty's settings
;;; or diagnostics.

;;; Code:

(in-package :stty.api)

(declaim (optimize (speed 3) (safety 1)))

;; struct termios of x86-64 glibc: four 32-bit mode words, c_line, c_cc[32],
;; three bytes of padding and the two speeds.
(defconstant +termios-size+ 60)
(defconstant +line-offset+ 16)
(defconstant +cc-offset+ 17)

(deftype termios-buf () `(simple-array (unsigned-byte 8) (,+termios-size+)))

(declaim (ftype (function () (values termios-buf &optional)) make-termios-buf)
         (ftype (function (termios-buf) (values u32 &optional)) tm-iflag
                tm-oflag tm-cflag tm-lflag)
         (ftype (function (termios-buf) (values (unsigned-byte 8) &optional))
                tm-line)
         (ftype (function (termios-buf (integer 0 40))
                          (values (unsigned-byte 8) &optional)) tm-cc)
         (ftype (function ((signed-byte 64) termios-buf)
                          (values u32 &optional))
                (setf tm-iflag) (setf tm-oflag) (setf tm-cflag)
                (setf tm-lflag))
         (ftype (function ((signed-byte 64) termios-buf)
                          (values (unsigned-byte 8) &optional))
                (setf tm-line))
         (ftype (function ((signed-byte 64) termios-buf (integer 0 40))
                          (values (unsigned-byte 8) &optional))
                (setf tm-cc))
         (ftype (function (t termios-buf) (values (or null errno) &optional))
                read-termios)
         (ftype (function (t t termios-buf) (values (or null errno) &optional))
                write-termios)
         (ftype (function (termios-buf) (values u32 &optional)) tm-ispeed
                tm-ospeed))

(defun make-termios-buf ()
  "Allocate a zeroed termios buffer."
  (make-array +termios-size+ :element-type '(unsigned-byte 8)
                             :initial-element 0))

(defmacro %with-termios-sap ((sap buf) &body body)
  "Run BODY with SAP pointing at the octets of the termios buffer BUF."
  (let ((pinned (gensym "BUF-")))
    `(let ((,pinned ,buf))
       (sb-sys:with-pinned-objects (,pinned)
         (let ((,sap (sb-sys:vector-sap ,pinned)))
           ,@body)))))

(defun %mode-word (m offset)
  (%with-termios-sap (sap m)
    (sb-sys:sap-ref-32 sap offset)))

(defun (setf %mode-word) (v m offset)
  (declare (type (integer #.(- (expt 2 63)) #.(1- (expt 2 64))) v))
  (let ((u (ldb (byte 32 0) v)))
    (%with-termios-sap (sap m)
      (setf (sb-sys:sap-ref-32 sap offset) u))
    u))

(defun tm-iflag (m) (%mode-word m 0))
(defun tm-oflag (m) (%mode-word m 4))
(defun tm-cflag (m) (%mode-word m 8))
(defun tm-lflag (m) (%mode-word m 12))

(defun tm-line (m)
  (aref (the termios-buf m) +line-offset+))

(defun tm-cc (m idx)
  (aref (the termios-buf m) (+ +cc-offset+ idx)))

(defun (setf tm-iflag) (v m) (setf (%mode-word m 0) v))
(defun (setf tm-oflag) (v m) (setf (%mode-word m 4) v))
(defun (setf tm-cflag) (v m) (setf (%mode-word m 8) v))
(defun (setf tm-lflag) (v m) (setf (%mode-word m 12) v))

(defun (setf tm-line) (v m)
  (setf (aref (the termios-buf m) +line-offset+) (ldb (byte 8 0) v)))

(defun (setf tm-cc) (v m idx)
  (setf (aref (the termios-buf m) (+ +cc-offset+ idx)) (ldb (byte 8 0) v)))

(defun read-termios (fd buf)
  (%with-termios-sap (sap buf)
    (unless (zerop (%tcgetattr fd sap))
      (errno))))

(defun write-termios (fd action buf)
  (%with-termios-sap (sap buf)
    (unless (zerop (%tcsetattr fd action sap))
      (errno))))

(defun tm-ispeed (buf)
  (%with-termios-sap (sap buf)
    (%cfgetispeed sap)))

(defun tm-ospeed (buf)
  (%with-termios-sap (sap buf)
    (%cfgetospeed sap)))

(defun set-tm-ispeed (buf baud)
  (%with-termios-sap (sap buf)
    (zerop (%cfsetispeed sap baud))))

(defun set-tm-ospeed (buf baud)
  (%with-termios-sap (sap buf)
    (zerop (%cfsetospeed sap baud))))

(defun termios-to-octets (buf)
  "Serialize BUF to x86_64 glibc struct termios octets for ---debug byte
matching. NOT a portable serializer: offsets 16 (c_line), 17..48 (c_cc[32]), 52
(c_ispeed), and 56 (c_ospeed) are specific to Linux x86_64 glibc ---debug
output."
  (declare (type termios-buf buf))
  #+linux
  (let ((out (make-array (+ 17 +nccs+ 11) :element-type '(unsigned-byte 8)
                         :initial-element 0)))
    (flet ((put32 (off val)
             (setf (aref out off)       (ldb (byte 8 0) val)
                   (aref out (+ off 1)) (ldb (byte 8 8) val)
                   (aref out (+ off 2)) (ldb (byte 8 16) val)
                   (aref out (+ off 3)) (ldb (byte 8 24) val))))
      (put32 0  (tm-iflag buf))
      (put32 4  (tm-oflag buf))
      (put32 8  (tm-cflag buf))
      (put32 12 (tm-lflag buf))
      (setf (aref out 16) (tm-line buf))
      (dotimes (i +nccs+)
        (setf (aref out (+ 17 i)) (tm-cc buf i)))
      (put32 (+ 17 +nccs+ 3) (tm-ispeed buf))
      (put32 (+ 17 +nccs+ 7) (tm-ospeed buf)))
    out)
  #-linux
  (progn
    (declare (ignore buf))
    (make-array 0 :element-type '(unsigned-byte 8))))

;;; termios.cl ends here
