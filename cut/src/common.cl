;;; common.cl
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

;;; Searching and moving bytes, and the buffer that the output is written
;;; from.  Nothing here knows about ranges or fields.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %memchr))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memchr" %memchr) sb-sys:system-area-pointer
    (s sb-sys:system-area-pointer)
    (c sb-alien:int)
    (n sb-alien:unsigned-long)))

(declaim (inline %memmove))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memmove" %memmove) sb-sys:system-area-pointer
    (to sb-sys:system-area-pointer)
    (from sb-sys:system-area-pointer)
    (n sb-alien:unsigned-long)))

(declaim (inline %memrchr))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memrchr" %memrchr)
      sb-sys:system-area-pointer
    (s sb-sys:system-area-pointer)
    (c sb-alien:int)
    (n sb-alien:unsigned-long)))

(declaim (inline find-last-byte))
(defun find-last-byte (sap start end byte)
  "The offset of the last BYTE in SAP[START..END), or -1 if there is none."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (unsigned-byte 8) byte))
  ;; memrchr returns a SAP, which gets boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (>= start end)
      -1
      (let ((hit (%memrchr (sb-sys:sap+ sap start) byte (- end start))))
        (if (zerop (sb-sys:sap-int hit))
            -1
            (the fixnum (- (sb-sys:sap-int hit) (sb-sys:sap-int sap)))))))

(declaim (inline find-byte))
(defun find-byte (sap start end byte)
  "The offset of the first BYTE in SAP[START..END), or -1 if there is none."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (unsigned-byte 8) byte))
  ;; memchr returns a SAP, which gets boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (>= start end)
      -1
      (let ((hit (%memchr (sb-sys:sap+ sap start) byte (- end start))))
        (if (zerop (sb-sys:sap-int hit))
            -1
            (the fixnum (- (sb-sys:sap-int hit) (sb-sys:sap-int sap)))))))

;;; The output buffer

(defconstant +output-size+ (* 128 1024)
  "How many bytes the output buffer holds before it is written.")

(defstruct (outbuf (:copier nil)
                   (:constructor make-outbuf (fd)))
  "Bytes that wait to be written to the descriptor FD. SAP points at the buffer,
and the first FILL bytes are waiting. ERROR is the errno of the first write that
failed. After that nothing more is written."
  (fd 1 :type fixnum)
  (sap (alloc-pages +output-size+) :type sb-sys:system-area-pointer)
  (fill 0 :type fixnum)
  (error nil :type (or null fixnum)))

(defun outbuf-flush (out)
  "Write what OUT holds. Returns the errno if a write failed, or NIL."
  (declare (type outbuf out))
  (when (and (plusp (outbuf-fill out)) (null (outbuf-error out)))
    (setf (outbuf-error out)
          (full-write (outbuf-fd out) (outbuf-sap out) (outbuf-fill out))))
  (setf (outbuf-fill out) 0)
  (outbuf-error out))

(declaim (inline outbuf-put-byte))
(defun outbuf-put-byte (out byte)
  "Add BYTE to OUT."
  (declare (type outbuf out)
           (type (unsigned-byte 8) byte))
  (when (= (outbuf-fill out) +output-size+)
    (outbuf-flush out))
  (setf (sb-sys:sap-ref-8 (outbuf-sap out) (outbuf-fill out)) byte)
  (incf (outbuf-fill out)))

(defun outbuf-put-span (out sap start end)
  "Add the bytes SAP[START..END) to OUT."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((n (- end start)))
    (declare (type fixnum n))
    ;; The pointer gets boxed, because full-write is not inline.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (when (> n (- +output-size+ (outbuf-fill out)))
      (outbuf-flush out))
    (cond
      ((> n +output-size+)
       (unless (outbuf-error out)
         (setf (outbuf-error out)
               (full-write (outbuf-fd out) (sb-sys:sap+ sap start) n))))
      (t
       (sb-kernel:system-area-ub8-copy sap start (outbuf-sap out)
                                       (outbuf-fill out) n)
       (incf (outbuf-fill out) n)))))

(defun outbuf-put-octets (out octets)
  "Add the bytes in the vector OCTETS to OUT."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (loop for byte across octets
        do (outbuf-put-byte out byte)))

;;; common.cl ends here
