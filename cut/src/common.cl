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

(declaim (inline %memcpy))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memcpy" %memcpy) sb-alien:void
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
  "How many bytes the output buffer holds at first, before it is written.")

(defstruct (outbuf (:copier nil)
                   (:constructor make-outbuf (fd)))
  "Bytes that wait to be written to the descriptor FD. SAP points at the buffer,
which holds SIZE bytes, and the first FILL bytes are waiting. ERROR is the errno
of the first write that failed. After that nothing more is written."
  (fd 1 :type fixnum)
  (size +output-size+ :type fixnum)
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

(defun outbuf-reserve (out n)
  "Make room in OUT for N more bytes: write what it holds, and make the buffer
bigger if N is more than it can hold."
  (declare (type outbuf out)
           (type fixnum n))
  (outbuf-flush out)
  (when (> n (outbuf-size out))
    (let ((size (* 4096 (ceiling n 4096))))
      (declare (type fixnum size))
      (%free (outbuf-sap out))
      (setf (outbuf-sap out) (alloc-pages size)
            (outbuf-size out) size)))
  nil)

(declaim (inline outbuf-put-byte))
(defun outbuf-put-byte (out byte)
  "Add BYTE to OUT."
  (declare (type outbuf out)
           (type (unsigned-byte 8) byte))
  (when (= (outbuf-fill out) (outbuf-size out))
    (outbuf-flush out))
  (setf (sb-sys:sap-ref-8 (outbuf-sap out) (outbuf-fill out)) byte)
  (incf (outbuf-fill out)))

(declaim (inline %copy-small))
(defun %copy-small (from from-offset to to-offset n)
  "Copy N bytes, under 16 of them, from FROM at FROM-OFFSET to TO at TO-OFFSET
with one or two loads and stores."
  (declare (type sb-sys:system-area-pointer from to)
           (type fixnum from-offset to-offset n))
  (cond
    ((>= n 8)
     (let ((head (sb-sys:sap-ref-64 from from-offset))
           (tail (sb-sys:sap-ref-64 from (+ from-offset (- n 8)))))
       (setf (sb-sys:sap-ref-64 to to-offset) head
             (sb-sys:sap-ref-64 to (+ to-offset (- n 8))) tail)))
    ((>= n 4)
     (let ((head (sb-sys:sap-ref-32 from from-offset))
           (tail (sb-sys:sap-ref-32 from (+ from-offset (- n 4)))))
       (setf (sb-sys:sap-ref-32 to to-offset) head
             (sb-sys:sap-ref-32 to (+ to-offset (- n 4))) tail)))
    (t
     (loop for i of-type fixnum from 0 below n
           do (setf (sb-sys:sap-ref-8 to (+ to-offset i))
                    (sb-sys:sap-ref-8 from (+ from-offset i))))))
  nil)

(declaim (inline %copy-bytes))
(defun %copy-bytes (from from-offset to to-offset n)
  "Copy N bytes from FROM at FROM-OFFSET to TO at TO-OFFSET.  Spans of under 16
bytes, which are most of them, are copied with one or two loads and stores, and
longer ones with memcpy."
  (declare (type sb-sys:system-area-pointer from to)
           (type fixnum from-offset to-offset n))
  (if (>= n 16)
      (%memcpy (sb-sys:sap+ to to-offset) (sb-sys:sap+ from from-offset) n)
      (%copy-small from from-offset to to-offset n))
  nil)

(defun %put-span-slow (out sap start end)
  "Add the bytes SAP[START..END) to OUT when they do not fit in what is left of
its buffer: write the buffer first, and make it bigger if they are more than it
holds."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (outbuf-reserve out n)
    (%copy-bytes sap start (outbuf-sap out) 0 n)
    (setf (outbuf-fill out) n)))

(declaim (inline outbuf-put-span))
(defun outbuf-put-span (out sap start end)
  "Add the bytes SAP[START..END) to OUT."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (cond
      ((<= n (- (outbuf-size out) (outbuf-fill out)))
       (%copy-bytes sap start (outbuf-sap out) (outbuf-fill out) n)
       (incf (outbuf-fill out) n))
      (t (%put-span-slow out sap start end)))))

(declaim (inline %copy-inline))
(defun %copy-inline (from from-offset to to-offset n)
  "Copy N bytes like %COPY-BYTES, but without any call: eight bytes at a time
for 16 or more."
  (declare (type sb-sys:system-area-pointer from to)
           (type fixnum from-offset to-offset n))
  (if (>= n 16)
      (loop for i of-type fixnum from 0 below (- n 8) by 8
            do (setf (sb-sys:sap-ref-64 to (+ to-offset i))
                     (sb-sys:sap-ref-64 from (+ from-offset i)))
            finally (setf (sb-sys:sap-ref-64 to (+ to-offset (- n 8)))
                          (sb-sys:sap-ref-64 from (+ from-offset (- n 8)))))
      (%copy-small from from-offset to to-offset n))
  nil)

(defun outbuf-put-octets (out octets)
  "Add the bytes in the vector OCTETS to OUT."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (loop for byte across octets
        do (outbuf-put-byte out byte)))

;;; common.cl ends here
