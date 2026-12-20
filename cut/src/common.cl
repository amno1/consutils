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

(defmacro %define-byte-finder (name fn docstring)
  `(progn
     (declaim (inline ,name))
     (defun ,name (sap start end byte)
       ,docstring
       (declare (type sb-sys:system-area-pointer sap)
                (type fixnum start end)
                (type (unsigned-byte 8) byte))
       ;; memchr/memrchr returns a SAP, which gets boxed.
       (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
       (if (>= start end)
           -1
           (let ((hit (,fn (sb-sys:sap+ sap start) byte (- end start))))
             (if (zerop (sb-sys:sap-int hit))
                 -1
                 (the fixnum (sb-sys:sap- hit sap))))))))

(%define-byte-finder find-last-byte %memrchr
  "The offset of the last BYTE in SAP[START..END), or -1 if there is none.")

(%define-byte-finder find-byte %memchr
  "The offset of the first BYTE in SAP[START..END), or -1 if there is none.")

;;; The output buffer

(defconstant +output-size+ (* 128 1024)
  "How many bytes the output buffer holds at first, before it is written.")

(defstruct (outbuf (:copier nil)
                   (:constructor make-outbuf (fd))
                   (:constructor %make-borrowed-outbuf
                                 (fd sap size &aux (owned-p nil))))
  "Bytes that wait to be written to the descriptor FD. SAP points at the buffer,
which holds SIZE bytes, and the first FILL bytes are waiting. ERROR is the errno
of the first write that failed. After that nothing more is written. When OWNED-P
is NIL, SAP is borrowed and not freed. When WRITE-FN is non-NIL, it is called as
(FUNCALL WRITE-FN SAP N) instead of writing directly to FD."
  (fd 1 :type fixnum)
  (size +output-size+ :type fixnum)
  (sap (alloc-pages +output-size+) :type sb-sys:system-area-pointer)
  (fill 0 :type fixnum)
  (error nil :type (or null fixnum))
  (owned-p t :type boolean)
  (write-fn nil :type (or null function)))

(defun free-outbuf (out)
  "Release the foreign buffer owned by OUT."
  (declare (type outbuf out))
  ;; Storing a pointer in a slot boxes it.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (outbuf-owned-p out)
             (not (zerop (sb-sys:sap-int (outbuf-sap out)))))
    (%free (outbuf-sap out))
    (setf (outbuf-sap out) (sb-sys:int-sap 0)
          (outbuf-size out) 0
          (outbuf-fill out) 0))
  nil)

(defmacro with-outbuf ((var fd) &body body)
  "Bind VAR to a new OUTBUF for FD and free its pages when BODY exits."
  `(let ((,var (make-outbuf ,fd)))
     (unwind-protect
          (progn ,@body)
       (free-outbuf ,var))))

(defun outbuf-flush (out)
  "Write what OUT holds. Returns the errno if a write failed, or NIL."
  (declare (type outbuf out))
  (when (and (plusp (outbuf-fill out)) (null (outbuf-error out)))
    (let ((fn (outbuf-write-fn out)))
      (setf (outbuf-error out)
            (if fn
                (funcall fn (outbuf-sap out) (outbuf-fill out))
                (full-write (outbuf-fd out) (outbuf-sap out)
                            (outbuf-fill out))))))
  (setf (outbuf-fill out) 0)
  (outbuf-error out))

(defun outbuf-reserve (out n)
  "Make room in OUT for N more bytes: write what it holds, and make the buffer
bigger if N is more than it can hold."
  (declare (type outbuf out)
           (type fixnum n))
  (outbuf-flush out)
  (when (> n (outbuf-size out))
    (let ((size (max (* 2 (outbuf-size out))
                     (* 4096 (ceiling n 4096)))))
      (declare (type fixnum size))
      (when (outbuf-owned-p out)
        (%free (outbuf-sap out)))
      (setf (outbuf-sap out) (alloc-pages size)
            (outbuf-size out) size
            (outbuf-owned-p out) t)))
  nil)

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

(defmacro %copy-vec (sap-ref from from-offset to to-offset n width)
  "Copy N >= WIDTH bytes from FROM+FROM-OFFSET to TO+TO-OFFSET using SIMD
SAP-REF loads/stores of WIDTH bytes with an overlapping tail store."
  (let ((f (gensym "FROM"))
        (fo (gensym "FOFF"))
        (tr (gensym "TO"))
        (to-off (gensym "TOFF"))
        (len (gensym "LEN"))
        (tail (gensym "TAIL"))
        (i (gensym "I")))
    `(let ((,f ,from)
           (,fo ,from-offset)
           (,tr ,to)
           (,to-off ,to-offset)
           (,len ,n))
       (declare (type sb-sys:system-area-pointer ,f ,tr)
                (type fixnum ,fo ,to-off ,len))
       (let ((,tail (the fixnum (- ,len ,width))))
         (declare (type fixnum ,tail))
         (loop for ,i of-type fixnum from 0 below ,tail by ,width
               do (setf (,sap-ref ,tr (the fixnum (+ ,to-off ,i)))
                        (,sap-ref ,f (the fixnum (+ ,fo ,i)))))
         (setf (,sap-ref ,tr (the fixnum (+ ,to-off ,tail)))
               (,sap-ref ,f (the fixnum (+ ,fo ,tail))))))))

(defmacro %copy-large-inline/tier (tier from from-offset to to-offset n)
  "Copy N >= 16 non-overlapping bytes without calls for compile-time SIMD TIER
(:AVX512, :AVX2, or NIL)."
  (case tier
    (:avx512
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(locally (declare (optimize (speed 3) (safety 0)))
        (cond
          ((>= ,n 64)
           (%copy-vec sb-simd-avx512bw:u8.64-sap-ref
                      ,from ,from-offset ,to ,to-offset ,n 64))
          ((>= ,n 32)
           (let ((head (sb-simd-avx2:u8.32-sap-ref ,from ,from-offset))
                 (tail-off (the fixnum (- ,n 32))))
             (setf (sb-simd-avx2:u8.32-sap-ref ,to ,to-offset) head
                   (sb-simd-avx2:u8.32-sap-ref ,to (+ ,to-offset tail-off))
                   (sb-simd-avx2:u8.32-sap-ref ,from (+ ,from-offset tail-off)))))
          (t
           (let ((head (sb-simd-sse2:u8.16-sap-ref ,from ,from-offset))
                 (tail-off (the fixnum (- ,n 16))))
             (setf (sb-simd-sse2:u8.16-sap-ref ,to ,to-offset) head
                   (sb-simd-sse2:u8.16-sap-ref ,to (+ ,to-offset tail-off))
                   (sb-simd-sse2:u8.16-sap-ref ,from (+ ,from-offset tail-off)))))))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "SB-SIMD-AVX512BW is not available"))
    (:avx2
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(locally (declare (optimize (speed 3) (safety 0)))
        (cond
          ((>= ,n 32)
           (%copy-vec sb-simd-avx2:u8.32-sap-ref
                      ,from ,from-offset ,to ,to-offset ,n 32))
          (t
           (let ((head (sb-simd-sse2:u8.16-sap-ref ,from ,from-offset))
                 (tail-off (the fixnum (- ,n 16))))
             (setf (sb-simd-sse2:u8.16-sap-ref ,to ,to-offset) head
                   (sb-simd-sse2:u8.16-sap-ref ,to (+ ,to-offset tail-off))
                   (sb-simd-sse2:u8.16-sap-ref ,from (+ ,from-offset tail-off)))))))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "SB-SIMD-AVX2 is not available"))
    (t
     `(loop for i of-type fixnum from 0 below (- ,n 8) by 8
            do (setf (sb-sys:sap-ref-64 ,to (+ ,to-offset i))
                     (sb-sys:sap-ref-64 ,from (+ ,from-offset i)))
            finally (setf (sb-sys:sap-ref-64 ,to (+ ,to-offset (- ,n 8)))
                          (sb-sys:sap-ref-64 ,from (+ ,from-offset (- ,n 8))))))))

(defmacro %copy-large-inline (from from-offset to to-offset n)
  "Copy N >= 16 non-overlapping bytes without calls, using the widest SIMD
loads/stores available in this build."
  (case (regex-simd-width 1)
    (64 `(%copy-large-inline/tier :avx512 ,from ,from-offset ,to ,to-offset ,n))
    (32 `(%copy-large-inline/tier :avx2 ,from ,from-offset ,to ,to-offset ,n))
    (t  `(%copy-large-inline/tier nil ,from ,from-offset ,to ,to-offset ,n))))

(defmacro %copy-inline/tier (tier from from-offset to to-offset n)
  "Copy N bytes without calls using compile-time SIMD TIER."
  (let ((f (gensym "FROM"))
        (fo (gensym "FOFF"))
        (tr (gensym "TO"))
        (to-off (gensym "TOFF"))
        (len (gensym "LEN")))
    `(let ((,f ,from)
           (,fo ,from-offset)
           (,tr ,to)
           (,to-off ,to-offset)
           (,len ,n))
       (declare (type sb-sys:system-area-pointer ,f ,tr)
                (type fixnum ,fo ,to-off ,len))
       (if (>= ,len 16)
           (%copy-large-inline/tier ,tier ,f ,fo ,tr ,to-off ,len)
           (%copy-small ,f ,fo ,tr ,to-off ,len))
       nil)))

(declaim (inline %copy-inline))
(defun %copy-inline (from from-offset to to-offset n)
  "Copy N bytes like %COPY-BYTES, but without any call: SIMD vectors when
available, otherwise eight bytes at a time for 16 or more."
  (declare (type sb-sys:system-area-pointer from to)
           (type fixnum from-offset to-offset n))
  (if (>= n 16)
      (%copy-large-inline from from-offset to to-offset n)
      (%copy-small from from-offset to to-offset n))
  nil)

;;; Unchecked inline primitives; callers ensure room beforehand.

(declaim (inline %put-byte-inline))
(defun %put-byte-inline (out-sap out-fill byte)
  "Write BYTE to OUT-SAP at OUT-FILL without checking capacity and return the
new fill."
  (declare (type sb-sys:system-area-pointer out-sap)
           (type fixnum out-fill)
           (type (unsigned-byte 8) byte))
  (setf (sb-sys:sap-ref-8 out-sap out-fill) byte)
  (the fixnum (1+ out-fill)))

(defmacro %put-span-inline/tier (tier out-sap out-fill sap start end)
  "Copy SAP[START..END) to OUT-SAP at OUT-FILL using compile-time SIMD TIER."
  (let ((os (gensym "OSAP"))
        (of (gensym "OFILL"))
        (sp (gensym "SAP"))
        (s (gensym "START"))
        (e (gensym "END"))
        (n (gensym "N")))
    `(let* ((,os ,out-sap)
            (,of ,out-fill)
            (,sp ,sap)
            (,s ,start)
            (,e ,end)
            (,n (the fixnum (- ,e ,s))))
       (declare (type sb-sys:system-area-pointer ,os ,sp)
                (type fixnum ,of ,s ,e ,n))
       (%copy-inline/tier ,tier ,sp ,s ,os ,of ,n)
       (the fixnum (+ ,of ,n)))))

(declaim (inline %put-span-inline))
(defun %put-span-inline (out-sap out-fill sap start end)
  "Copy SAP[START..END) to OUT-SAP at OUT-FILL without checking capacity or
making a foreign call, and return the new fill."
  (declare (type sb-sys:system-area-pointer out-sap sap)
           (type fixnum out-fill start end))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (%copy-inline sap start out-sap out-fill n)
    (the fixnum (+ out-fill n))))

(declaim (inline %put-octets-inline))
(defun %put-octets-inline (out-sap out-fill octets)
  "Copy OCTETS to OUT-SAP at OUT-FILL without checking capacity or making a
foreign call, and return the new fill."
  (declare (type sb-sys:system-area-pointer out-sap)
           (type fixnum out-fill)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (loop with n of-type fixnum = (length octets)
        for i of-type fixnum from 0 below n
        do (setf (sb-sys:sap-ref-8 out-sap (+ out-fill i))
                 (aref octets i))
        finally (return (the fixnum (+ out-fill n)))))

;;; Checked writers

(declaim (inline outbuf-put-byte))
(defun outbuf-put-byte (out byte)
  "Add BYTE to OUT."
  (declare (type outbuf out)
           (type (unsigned-byte 8) byte))
  (when (= (outbuf-fill out) (outbuf-size out))
    (outbuf-flush out))
  (setf (outbuf-fill out)
        (%put-byte-inline (outbuf-sap out) (outbuf-fill out) byte)))

(defun %put-span-slow (out sap start end)
  "Add the bytes SAP[START..END) to OUT when they do not fit in what is left of
its buffer. Spans at least as large as OUT are written straight from SAP."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  ;; The pointer is boxed when it is passed on to the write function.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (outbuf-flush out)
    (cond
      ((>= n (outbuf-size out))
       (when (null (outbuf-error out))
         (let ((fn (outbuf-write-fn out))
               (src (sb-sys:sap+ sap start)))
           (setf (outbuf-error out)
                 (if fn
                     (funcall fn src n)
                     (full-write (outbuf-fd out) src n))))))
      (t
       (%copy-bytes sap start (outbuf-sap out) 0 n)
       (setf (outbuf-fill out) n)))))

(declaim (inline outbuf-put-span))
(defun outbuf-put-span (out sap start end)
  "Add the bytes SAP[START..END) to OUT."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((n (- end start))
        (fill (outbuf-fill out)))
    (declare (type fixnum n fill))
    (cond
      ((<= n (- (outbuf-size out) fill))
       (setf (outbuf-fill out)
             (if (>= n 16)
                 (progn
                   (%memcpy (sb-sys:sap+ (outbuf-sap out) fill)
                            (sb-sys:sap+ sap start) n)
                   (the fixnum (+ fill n)))
                 (%put-span-inline (outbuf-sap out) fill sap start end))))
      (t (%put-span-slow out sap start end)))))

(defun %put-octets-slow (out octets)
  "Add OCTETS to OUT when it does not fit in what is left of its buffer."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((n (length octets)))
    (declare (type fixnum n))
    (outbuf-reserve out n)
    (setf (outbuf-fill out)
          (if (>= n 16)
              (sb-sys:with-pinned-objects (octets)
                (%memcpy (outbuf-sap out) (sb-sys:vector-sap octets) n)
                n)
              (%put-octets-inline (outbuf-sap out) 0 octets)))))

(declaim (inline outbuf-put-octets))
(defun outbuf-put-octets (out octets)
  "Add the bytes in the vector OCTETS to OUT."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((n (length octets))
        (fill (outbuf-fill out)))
    (declare (type fixnum n fill))
    (cond
      ((<= n (- (outbuf-size out) fill))
       (setf (outbuf-fill out)
             (%put-octets-inline (outbuf-sap out) fill octets)))
      (t (%put-octets-slow out octets)))))

;;; common.cl ends here
