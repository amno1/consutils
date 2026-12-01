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

;;; The sb-posix termios structure: allocation, field accessors (including
;;; the Linux c_line byte), reading, writing and line speeds.  Nothing here
;;; knows about stty's settings or diagnostics.

;;; Code:

(in-package :stty.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype termios-buf () 'sb-posix:termios)
(deftype u32 () '(unsigned-byte 32))

(declaim (ftype (function () (values termios-buf &optional)) make-termios-buf)
         (ftype (function (termios-buf) (values u32 &optional)) tm-iflag
                tm-oflag tm-cflag tm-lflag)
         (ftype (function (termios-buf) (values (unsigned-byte 8) &optional))
                tm-line)
         (ftype (function (termios-buf (integer 0 40))
                          (values (unsigned-byte 8) &optional)) tm-cc)
         (ftype (function ((signed-byte 64) termios-buf) (values u32 &optional))
                (setf tm-iflag) (setf tm-oflag) (setf tm-cflag) (setf tm-lflag))
         (ftype (function ((signed-byte 64) termios-buf)
                          (values (unsigned-byte 8) &optional)) (setf tm-line))
         (ftype (function ((signed-byte 64) termios-buf (integer 0 40))
                          (values (unsigned-byte 8) &optional))
                (setf tm-cc))
         (ftype (function (t termios-buf) (values (or null errno) &optional))
                read-termios)
         (ftype (function (t t termios-buf) (values (or null errno) &optional))
                write-termios)
         (ftype (function (termios-buf) (values u32 &optional)) tm-ispeed
                tm-ospeed))

#+linux
(let ((probe (make-instance 'sb-posix:termios
                            :iflag 0 :oflag 0 :cflag 0 :lflag 0
                            :cc (make-array +nccs+ :initial-element 0))))
  (assert (and (slot-exists-p probe 'sb-posix::remaining-fields)
               (plusp (length (the (simple-array (unsigned-byte 8) (*))
                                   (slot-value probe
                                               'sb-posix::remaining-fields)))))
          ()
          "sb-posix:termios lacks internal slot sb-posix::remaining-fields ~
           needed for Linux c_line"))

(defun make-termios-buf ()
  "Allocate an initialized sb-posix:termios instance."
  (let ((buf (make-instance 'sb-posix:termios
                            :iflag 0
                            :oflag 0
                            :cflag 0
                            :lflag 0
                            :cc (make-array +nccs+ :initial-element 0))))
    ;; Guard for sb-posix variants whose REMAINING-FIELDS slot lacks an
    ;; :initform: on Linux x86_64 struct termios has 12 non-exported bytes
    ;; (c_line + pad + c_ispeed + c_ospeed).
    #+linux
    (unless (slot-boundp buf 'sb-posix::remaining-fields)
      (setf (slot-value buf 'sb-posix::remaining-fields)
            (make-array 12 :element-type '(unsigned-byte 8)
                        :initial-element 0)))
    buf))

(defun tm-iflag (m)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 32 0) (the integer (sb-posix:termios-iflag m))))
(defun tm-oflag (m)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 32 0) (the integer (sb-posix:termios-oflag m))))
(defun tm-cflag (m)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 32 0) (the integer (sb-posix:termios-cflag m))))
(defun tm-lflag (m)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 32 0) (the integer (sb-posix:termios-lflag m))))

;; Verified against sb-posix in SBCL 2.6.10.319.sbcl-512.131-b28826670b (Linux
;; x86_64): struct termios places c_line (1 byte) at offset 16 immediately
;; before c_cc[32], which sb-posix:define-protocol-class captures at index 0 of
;; REMAINING-FIELDS.
(defun tm-line (m)
  #+linux
  (ldb (byte 8 0)
       (aref (the (simple-array (unsigned-byte 8) (*))
                  (slot-value m 'sb-posix::remaining-fields))
             0))
  #-linux
  (progn (declare (ignore m)) 0))

(defun tm-cc (m idx)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 8 0)
       (the integer (aref (the simple-vector (sb-posix:termios-cc m)) idx))))

(defun (setf tm-iflag) (v m)
  (let ((u (ldb (byte 32 0) v)))
    (setf (sb-posix:termios-iflag m) u)
    u))

(defun (setf tm-oflag) (v m)
  (let ((u (ldb (byte 32 0) v)))
    (setf (sb-posix:termios-oflag m) u)
    u))

(defun (setf tm-cflag) (v m)
  (let ((u (ldb (byte 32 0) v)))
    (setf (sb-posix:termios-cflag m) u)
    u))

(defun (setf tm-lflag) (v m)
  (let ((u (ldb (byte 32 0) v)))
    (setf (sb-posix:termios-lflag m) u)
    u))

(defun (setf tm-line) (v m)
  (let ((u (ldb (byte 8 0) v)))
    #+linux
    (setf (aref (the (simple-array (unsigned-byte 8) (*))
                     (slot-value m 'sb-posix::remaining-fields))
                0)
          u)
    #-linux
    (declare (ignore m))
    u))

(defun (setf tm-cc) (v m idx)
  (let ((u (ldb (byte 8 0) v)))
    (setf (aref (the simple-vector (sb-posix:termios-cc m)) idx) u)
    u))

(defun read-termios (fd buf)
  (handler-case
      (progn (sb-posix:tcgetattr fd buf) nil)
    (sb-posix:syscall-error (e) (sb-posix:syscall-errno e))))

(defun write-termios (fd action buf)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (progn (sb-posix:tcsetattr fd action buf) nil)
    (sb-posix:syscall-error (e) (sb-posix:syscall-errno e))))

(defun tm-ispeed (buf)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 32 0) (the integer (sb-posix:cfgetispeed buf))))

(defun tm-ospeed (buf)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ldb (byte 32 0) (the integer (sb-posix:cfgetospeed buf))))

(defun set-tm-ispeed (buf baud)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (progn (sb-posix:cfsetispeed baud buf) t)
    (sb-posix:syscall-error () nil)))

(defun set-tm-ospeed (buf baud)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (progn (sb-posix:cfsetospeed baud buf) t)
    (sb-posix:syscall-error () nil)))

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
