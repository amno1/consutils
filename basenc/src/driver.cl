;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Stream wrappers, wrap-write, and the run driver. Reads binary from
;;; in-file (or stdin), writes binary to stdout.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Binary stream helpers

(defun make-binary-stdout ()
  (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8)
                           :buffering :full :auto-close nil
                           :name "basenc-stdout"))


;;; Wrap-write

(defun wrap-write (stream bytes wrap-column current-column)
  "Write BYTES to STREAM, breaking lines at WRAP-COLUMN chars. Returns the
   new column. WRAP-COLUMN=0 writes without wrapping."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) wrap-column current-column))
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (zerop wrap-column)
      (progn (write-sequence bytes stream) current-column)
      (let* ((n (length bytes))
             ;; At most one newline for every line begun.
             (lines (make-array (+ n
                                   (ceiling (+ n current-column) wrap-column))
                                :element-type '(unsigned-byte 8))))
        (multiple-value-bind (size column)
            (sb-sys:with-pinned-objects (bytes lines)
              (wrap-lines-sap (sb-sys:vector-sap bytes) n
                              (sb-sys:vector-sap lines)
                              wrap-column current-column))
          (write-sequence lines stream :end size)
          column))))



;;; Encoding of the encodings that have no kernel

(defun read-block (fd buffer)
  "Fill the byte vector BUFFER from the file descriptor FD.  It is only left
partly filled at the end of the input.  Returns the number of bytes."
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer))
  (let ((have 0)
        (size (length buffer)))
    (declare (type fixnum have size))
    (sb-sys:with-pinned-objects (buffer)
      (loop while (< have size)
            do (let ((n (%read fd (sb-sys:sap+ (sb-sys:vector-sap buffer) have)
                               (- size have))))
                 (cond ((plusp n) (incf have n))
                       ((zerop n) (return))
                       ((/= (sb-alien:get-errno) sb-unix:eintr)
                        (fd-error "read error"))))))
    have))

(defun read-all (fd)
  "All the bytes readable from FD, as a byte vector."
  (let ((buf (make-array +enc-block-size+ :element-type '(unsigned-byte 8)))
        (chunks '())
        (total 0))
    (declare (type fixnum total))
    (loop for n of-type fixnum = (read-block fd buf)
          while (plusp n)
          do (push (subseq buf 0 n) chunks)
             (incf total n))
    (let ((all (make-array total :element-type '(unsigned-byte 8)))
          (pos total))
      (declare (type fixnum pos))
      (dolist (chunk chunks all)
        (decf pos (length (the (simple-array (unsigned-byte 8) (*)) chunk)))
        (replace all (the (simple-array (unsigned-byte 8) (*)) chunk)
                 :start1 pos)))))

(defun run-encode-base58 (in-fd out-stream wrap)
  "Base58 encode all bytes from IN-FD to OUT-STREAM with optional wrapping."
  (declare (type fixnum wrap))
  (let ((col (wrap-write out-stream (encode-base58 (read-all in-fd)) wrap 0)))
    (declare (type fixnum col))
    (when (and (plusp wrap) (plusp col))
      (write-byte 10 out-stream))))

(defun %alloc-aligned (bytes)
  "Allocate at least BYTES bytes with 64-byte alignment and size (POSIX/C11
aligned_alloc requires size to be a multiple of alignment)."
  (declare (type (and fixnum unsigned-byte) bytes)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((aligned (logandc2 (the (and fixnum unsigned-byte) (+ bytes 63)) 63))
         (size (if (zerop aligned) 64 aligned))
         (sap (%aligned-alloc 64 size)))
    (when (zerop (sb-sys:sap-int sap))
      (error "aligned_alloc(~d) failed: out of memory" size))
    sap))


;;; Base64 encoding straight from file descriptor to file descriptor.
;;;
;;; Like the wordcount driver this bypasses Lisp streams: read(2) into a
;;; 64-byte aligned buffer, run the kernel, write(2) the result.  Three buffers
;;; are used, input, encoded text, and (only when wrapping) the wrapped text;
;;; their sizes are chosen so that all three stay in the L2 cache.

(defconstant +fast-chunk-size+ (* 48 4096)
  "Input bytes per round, a multiple of 48 so that every round but the last
encodes whole 3-byte groups and whole AVX-512 blocks.")

(defun fd-error (what)
  (error "~a: ~a" what (sb-int:strerror (sb-alien:get-errno))))

(defun read-fully (fd buf size)
  "Read up to SIZE bytes from FD into BUF.  Fewer are only read at end of
file."
  (declare (type fixnum fd size)
           (type sb-sys:system-area-pointer buf))
  (let ((have 0))
    (declare (type fixnum have))
    (loop while (< have size)
          do (let ((n (%read fd (sb-sys:sap+ buf have) (- size have))))
               (cond ((plusp n) (incf have n))
                     ((zerop n) (return))
                     ((/= (sb-alien:get-errno) sb-unix:eintr)
                      (fd-error "read error")))))
    have))

(defun write-fully (fd buf size)
  (declare (type fixnum fd size)
           (type sb-sys:system-area-pointer buf))
  (let ((done 0))
    (declare (type fixnum done))
    (loop while (< done size)
          do (let ((n (%write fd (sb-sys:sap+ buf done) (- size done))))
               (cond ((plusp n) (incf done n))
                     ((zerop n) (error "write error: zero-byte write"))
                     ((/= (sb-alien:get-errno) sb-unix:eintr)
                      (fd-error "write error")))))))

(defun encode-fd-chunk-geometry (encoding)
  "Return (values chunk-bytes max-encoded-bytes) for streaming ENCODING so each
round emits whole groups and keeps L2 cache footprint small."
  (ecase encoding
    ((:base64 :base64url)
     (let ((c (* 48 4096))) (values c (* 4 (floor c 3)))))
    ((:base32 :base32hex)
     (let ((c (* 40 4096))) (values c (* 8 (floor c 5)))))
    (:base16
     (let ((c (* 32 4096))) (values c (* 2 c))))
    ((:base2msbf :base2lsbf)
     (let ((c (* 8 4096))) (values c (* 8 c))))
    (:z85
     (let ((c (* 32 4096))) (values c (* 5 (floor c 4)))))))

(defun %encode-raw (encoding impl in n dst)
  "Encode the N bytes at IN to DST in ENCODING with the IMPL kernels, without
breaking lines.  Return how many bytes were written."
  (declare (type fixnum n)
           (type sb-sys:system-area-pointer in dst)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ecase encoding
    ((:base64 :base64url)
     (kernel-call encode-base64 impl in n dst (eq encoding :base64url)))
    ((:base32 :base32hex)
     (kernel-call encode-base32 impl in n dst (eq encoding :base32hex)))
    (:base16
     (kernel-call encode-base16 impl in n dst))
    ((:base2msbf :base2lsbf)
     (kernel-call encode-base2 impl in n dst (eq encoding :base2msbf)))
    (:z85
     (encode-z85-sap in n dst :implementation impl))))

(defun %encode-lines (encoding impl in n wrapped enc wrap-column col)
  "Encode the N bytes at IN to WRAPPED in lines of WRAP-COLUMN characters, the
first of which already has COL.  ENC is room for the lines before they are
broken.  Return how many bytes were written and the new column."
  (declare (type fixnum n wrap-column col)
           (type sb-sys:system-area-pointer in wrapped enc)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ecase encoding
    ((:base64 :base64url)
     (encode-base64-lines-sap in n wrapped enc (eq encoding :base64url)
                              wrap-column col :implementation impl))
    ((:base32 :base32hex)
     (encode-base32-lines-sap in n wrapped enc (eq encoding :base32hex)
                              wrap-column col :implementation impl))
    ((:base16 :base2msbf :base2lsbf :z85)
     (let ((m (%encode-raw encoding impl in n enc)))
       (wrap-lines-sap enc m wrapped wrap-column col
                       :implementation impl)))))

(defun %encode-chunks (encoding impl in-fd out-fd wrap-column
                       in enc wrapped chunk-size)
  "Encode what is read from IN-FD to OUT-FD, CHUNK-SIZE bytes at a time.  IN,
ENC and WRAPPED are the buffers.  Return the column the output ends in."
  (declare (type fixnum in-fd out-fd wrap-column chunk-size)
           (type sb-sys:system-area-pointer in enc wrapped)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with col of-type fixnum = 0
        for n of-type fixnum = (read-fully in-fd in chunk-size)
        until (zerop n)
        do (when (and (eq encoding :z85) (not (zerop (mod n 4))))
             (error 'invalid-input
                    :message (concatenate
                              'string "invalid input (length must be "
                              "multiple of 4 characters)")))
           (if (plusp wrap-column)
               (multiple-value-bind (o new-col)
                   (%encode-lines encoding impl in n wrapped enc
                                  wrap-column col)
                 (declare (type fixnum o new-col))
                 (setf col new-col)
                 (write-fully out-fd wrapped o))
               (write-fully out-fd enc
                            (the fixnum
                                 (%encode-raw encoding impl in n enc))))
        while (= n chunk-size)
        finally (return col)))

(defun encode-fd
    (encoding in-fd out-fd wrap-column &key (implementation :auto))
  "Stream ENCODING (all fixed-group encodings except :base58) straight from
IN-FD to OUT-FD, breaking lines every WRAP-COLUMN characters (no breaks if 0)."
  (declare (type fixnum in-fd out-fd wrap-column))
  ;; Raw buffers and boxed words handed to the kernel and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (chunk-size encoded-size)
      (encode-fd-chunk-geometry encoding)
    (declare (type fixnum chunk-size encoded-size))
    (let ((impl (resolve-implementation implementation))
          (in (sb-sys:int-sap 0))
          (enc (sb-sys:int-sap 0))
          (wrapped (sb-sys:int-sap 0)))
      (declare (type sb-sys:system-area-pointer in enc wrapped))
      (unwind-protect
           (progn
             (setf in (%alloc-aligned (+ chunk-size 64))
                   enc (%alloc-aligned (+ encoded-size 64))
                   wrapped (if (plusp wrap-column)
                               (%alloc-aligned
                                (+ encoded-size
                                   (ceiling encoded-size wrap-column)
                                   128))
                               enc))
             (let ((col (%encode-chunks encoding impl in-fd out-fd wrap-column
                                        in enc wrapped chunk-size)))
               ;; A final newline unless the output is empty or ended in one.
               (when (and (plusp wrap-column) (plusp (the fixnum col)))
                 (setf (sb-sys:sap-ref-8 enc 0) 10)
                 (write-fully out-fd enc 1))))
        (when (and (plusp wrap-column)
                   (not (zerop (sb-sys:sap-int wrapped))))
          (%free wrapped))
        (unless (zerop (sb-sys:sap-int enc)) (%free enc))
        (unless (zerop (sb-sys:sap-int in)) (%free in))))))

(defun encode-base64-fd (in-fd out-fd wrap-column
                         &key url (implementation :auto)
                           (chunk-size +fast-chunk-size+))
  "Base64 encode everything readable from IN-FD to OUT-FD, in lines of
WRAP-COLUMN characters (no line breaks if 0)."
  (declare (ignore chunk-size))
  (encode-fd (if url :base64url :base64) in-fd out-fd wrap-column
             :implementation implementation))


;;; Decoding
;;;
;;; DECODE-ENGINE is the loop of GNU's do_decode: it reads, drops the bytes that
;;; are not in the alphabet if asked to, decodes slice by slice, and writes what
;;; each slice decoded before it looks at whether the slice was valid.

(defconstant +decode-buffer-size+ (* 48 4096))

(defconstant +base64url-block-size+ 5600
  "GNU decodes base64url in blocks of this many bytes, and rejects a whole
block, without writing any of it, if there is a `+' or `/' in it. For the other
encodings the block size does not show.")

(defun contains-base64-only-char-p (sap n)
  (declare (type sb-sys:system-area-pointer sap)
           (type (and fixnum unsigned-byte) n)
           (optimize (speed 3) (safety 1)))
  (dotimes (i n nil)
    (let ((c (sb-sys:sap-ref-8 sap i)))
      (when (or (= c 43) (= c 47)) (return t)))))

(defun filter-bytes (in n out keep)
  "Copy the bytes of IN whose entry in KEEP is 1 to OUT, return how many."
  (declare (type sb-sys:system-area-pointer in out)
           (type (and fixnum unsigned-byte) n)
           (type (simple-array (unsigned-byte 8) (256)) keep)
           (optimize (speed 3) (safety 1)))
  (let ((o 0))
    (declare (type (and fixnum unsigned-byte) o))
    (dotimes (i n o)
      (let ((c (sb-sys:sap-ref-8 in i)))
        (when (= 1 (aref keep c))
          (setf (sb-sys:sap-ref-8 out o) c)
          (incf o))))))

;; The buffers and state of one decoding.
;; Pointers in a structure are boxed.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (decoding (:copier nil) (:constructor %make-decoding))
    (decoder nil)
    (url nil)
    (write-fn #'identity :type function)
    (in (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (filtered (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (out (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    ;; base64url is decoded block by block, see +BASE64URL-BLOCK-SIZE+.
    (block (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (keep nil)
    (fill 0 :type fixnum)))

(defun %decode-and-write (state data n)
  "Decode the N bytes at DATA and write the result; false if invalid."
  (declare (type decoding state)
           (type sb-sys:system-area-pointer data)
           (type fixnum n))
  ;; Raw buffers handed to the decoder and the write function.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (o ok)
      (decode-slice (decoding-decoder state) data n (decoding-out state))
    (declare (type fixnum o))
    (when (plusp o)
      (funcall (decoding-write-fn state) (decoding-out state) o))
    ok))

(defun %decode-block (state)
  "Decode the collected base64url block; false if it is invalid."
  (declare (type decoding state))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (decoding-fill state)))
    (setf (decoding-fill state) 0)
    (and (not (contains-base64-only-char-p (decoding-block state) n))
         (%decode-and-write state (decoding-block state) n))))

(defun %decode-in-blocks (state data m)
  "Collect the M bytes at DATA into blocks and decode the full ones."
  (declare (type decoding state)
           (type sb-sys:system-area-pointer data)
           (type fixnum m))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with pos of-type fixnum = 0
        while (< pos m)
        do (let ((take (min (- m pos)
                            (- +base64url-block-size+ (decoding-fill state)))))
             (sb-kernel:system-area-ub8-copy data pos (decoding-block state)
                                             (decoding-fill state) take)
             (incf (decoding-fill state) take)
             (incf pos take)
             (when (and (= (decoding-fill state) +base64url-block-size+)
                        (not (%decode-block state)))
               (return nil)))
        finally (return t)))

(defun %decode-read (state n)
  "Decode the N bytes just read; false if they are invalid."
  (declare (type decoding state)
           (type fixnum n))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((data (decoding-filtered state))
         (m (if (decoding-keep state)
                (filter-bytes (decoding-in state) n data
                              (decoding-keep state))
                n)))
    (if (decoding-url state)
        (%decode-in-blocks state data m)
        (%decode-and-write state data m))))

(defun %decode-end (state)
  "Decode what is left at the end of the input; false if it is invalid."
  (declare (type decoding state))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (or (not (decoding-url state))
           (zerop (decoding-fill state))
           (%decode-block state))
       (multiple-value-bind (o ok bytes)
           (decode-finish (decoding-decoder state) (decoding-out state))
         (declare (type fixnum o))
         (when (plusp o)
           (funcall (decoding-write-fn state) (decoding-out state) o))
         (when (and bytes (plusp (length bytes)))
           (sb-sys:with-pinned-objects (bytes)
             (funcall (decoding-write-fn state) (sb-sys:vector-sap bytes)
                      (length bytes))))
         ok)))

(defun %decode-all (state read-fn buffer-size)
  "Read with READ-FN and decode to the end; true if all of it was valid."
  (declare (type decoding state)
           (type function read-fn)
           (type fixnum buffer-size))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for n of-type fixnum = (funcall read-fn (decoding-in state)
                                        buffer-size)
        while (plusp n)
        do (unless (%decode-read state n)
             (return nil))
        finally (return (%decode-end state))))

(defun %free-decoding (state)
  "Release the buffers of STATE."
  (declare (type decoding state))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((in (decoding-in state))
        (filtered (decoding-filtered state))
        (out (decoding-out state))
        (blk (decoding-block state)))
    (unless (zerop (sb-sys:sap-int in)) (%free in))
    (when (and (decoding-keep state)
               (not (zerop (sb-sys:sap-int filtered))))
      (%free filtered))
    (unless (zerop (sb-sys:sap-int out)) (%free out))
    (when (and (decoding-url state)
               (not (zerop (sb-sys:sap-int blk))))
      (%free blk))))

(defun %new-decoding (encoding ignore-garbage write-fn buffer-size)
  "Return the state for decoding ENCODING, its buffers allocated."
  (declare (type function write-fn)
           (type fixnum buffer-size))
  ;; Raw buffers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((keep (and ignore-garbage (keep-table encoding)))
         (url (eq encoding :base64url))
         (state (%make-decoding :decoder (make-decoder encoding)
                                :url url
                                :write-fn write-fn
                                :keep keep)))
    (handler-bind ((error (lambda (c)
                            (declare (ignore c))
                            (%free-decoding state))))
      (let ((in (%alloc-aligned (+ buffer-size 64))))
        (setf (decoding-in state) in
              (decoding-filtered state) (if keep
                                            (%alloc-aligned (+ buffer-size 64))
                                            in)
              ;; :base64url decodes whole +BASE64URL-BLOCK-SIZE+ blocks
              ;; regardless of BUFFER-SIZE, so size OUT for the larger of the
              ;; two.
              (decoding-out state) (%alloc-aligned
                                    (+ (if url
                                           (max buffer-size
                                                +base64url-block-size+)
                                           buffer-size)
                                       128)))
        (when url
          (setf (decoding-block state)
                (%alloc-aligned (+ +base64url-block-size+ 64))))))
    state))

(defun decode-engine (encoding ignore-garbage read-fn write-fn
                      &key (buffer-size +decode-buffer-size+))
  "Decode a stream.  READ-FN is called with a pointer and a size and returns the
number of bytes it put there, 0 at the end; WRITE-FN with a pointer and a count
of bytes to write.  Returns true if the whole input was valid, otherwise false,
after having written the bytes GNU basenc writes."
  (declare (type fixnum buffer-size))
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((state (%new-decoding encoding ignore-garbage write-fn buffer-size)))
    (unwind-protect (%decode-all state read-fn buffer-size)
      (%free-decoding state))))

(defun decode-fd (in-fd out-fd encoding ignore-garbage)
  "Decode everything readable from IN-FD to OUT-FD.  True if it was all valid."
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (decode-engine encoding ignore-garbage
                 (lambda (sap size)
                   (let ((n (loop (let ((n (%read in-fd sap size)))
                                    (cond ((>= n 0) (return n))
                                          ((/= (sb-alien:get-errno)
                                               sb-unix:eintr)
                                           (fd-error "read error")))))))
                     n))
                 (lambda (sap n) (write-fully out-fd sap n))))


;;; Main run

;;; Decoding an array in one go: no buffers to allocate, no copies. The result
;;; is made at the size the largest decoding of INPUT can have and cut back to
;;; what was decoded. Not for --ignore-garbage, which has to filter first; the
;;; stream decoder does that, and the invalid base64url, see DECODE-OCTETS.

(defun decoded-size-limit (encoding n)
  "At most so many bytes come out of N input bytes, and the decoders write
a few beyond the end of a group."
  (declare (type (and fixnum unsigned-byte) n))
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (+ 8 (ecase encoding
         ((:base64 :base64url) (* 3 (ceiling n 4)))
         ((:base32 :base32hex) (* 5 (ceiling n 8)))
         (:base16 (ash n -1))
         ((:base2msbf :base2lsbf) (ceiling n 8))
         (:z85 (* 4 (ceiling n 5)))
         (:base58 0))))

(defun decode-octets-directly (encoding input)
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (dec (make-decoder encoding))
         (out (if (eq encoding :base58)
                  (make-array 0 :element-type '(unsigned-byte 8))
                  (make-array (decoded-size-limit encoding n)
                              :element-type '(unsigned-byte 8))))
         (size 0)
         (ok nil)
         (tail nil))
    (declare (type fixnum n size))
    (sb-sys:with-pinned-objects (input out)
      (let ((in-sap (sb-sys:vector-sap input))
            (out-sap (sb-sys:vector-sap out)))
        (multiple-value-bind (o slice-ok) (decode-slice dec in-sap n out-sap)
          (declare (type fixnum o))
          (setf size o ok slice-ok)
          (when slice-ok
            (multiple-value-bind (o2 finish-ok bytes)
                (decode-finish dec (sb-sys:sap+ out-sap o))
              (declare (type fixnum o2))
              (incf size o2)
              (setf ok finish-ok tail bytes))))))
    ;; base58 returns its bytes at the end
    (cond (tail (values tail ok))
          ((= size (length out)) (values out ok))
          (t (values (sb-kernel:%shrink-vector out size) ok)))))

(defun decode-octets (encoding input &key ignore-garbage buffer-size)
  "Decode the byte vector INPUT as GNU basenc -d does.  Returns the bytes that
would be written, and whether the input was valid.  BUFFER-SIZE is the size of
the blocks it is read in by the stream decoder, which is then the one used; a
small one is for tests of what happens at the boundaries."
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (if (or ignore-garbage buffer-size)
      (decode-octets-streaming encoding input ignore-garbage buffer-size)
      (multiple-value-bind (bytes ok) (decode-octets-directly encoding input)
        ;; Valid base64url has no `+' or `/' in it.  If it is invalid it may be
        ;; because of one, and GNU's way with those, a block at a time, is the
        ;; stream decoder's.
        (if (or ok (not (eq encoding :base64url)))
            (values bytes ok)
            (decode-octets-streaming encoding input nil nil)))))

(declaim (inline %octets))
(defun %octets (length)
  "Return a new byte vector of LENGTH bytes."
  (declare (type fixnum length))
  (make-array length :element-type '(unsigned-byte 8)))

(defun %streaming-decoded-estimate (encoding n)
  "Initial output capacity for streaming decode of N bytes under ENCODING."
  (declare (type (and fixnum unsigned-byte) n)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (max 64 (ecase encoding
            ((:base64 :base64url) (ceiling (* n 3) 4))
            ((:base32 :base32hex) (ceiling (* n 5) 8))
            (:base16 (ceiling n 2))
            ((:base2msbf :base2lsbf) (ceiling n 8))
            (:z85 (ceiling (* n 4) 5))
            (:base58 n))))

(defun decode-octets-streaming (encoding input ignore-garbage buffer-size)
  "Decode the byte vector INPUT as GNU basenc -d does.  Returns the bytes that
would be written, and whether the input was valid.  BUFFER-SIZE is the size of
the blocks it is read in, by default all of INPUT up to a limit; a small one is
for tests of what happens at the boundaries."
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((pos 0)
         (n (length input))
         (result (make-array (%streaming-decoded-estimate encoding n)
                             :element-type '(unsigned-byte 8)))
         (size 0))
    (declare (type fixnum pos n size)
             (type (simple-array (unsigned-byte 8) (*)) result))
    (let ((ok (decode-engine encoding ignore-garbage
                             (lambda (sap max)
                               (let ((take (min max (- n pos))))
                                 (sb-sys:with-pinned-objects (input)
                                   (sb-kernel:system-area-ub8-copy
                                    (sb-sys:vector-sap input) pos sap 0 take))
                                 (incf pos take)
                                 take))
                             (lambda (sap count)
                               (declare (type fixnum count))
                               (when (> (+ size count) (length result))
                                 (let ((bigger
                                        (%octets (max (* 2 (length result))
                                                       (+ size count)))))
                                   (replace bigger result :end2 size)
                                   (setf result bigger)))
                               (sb-sys:with-pinned-objects (result)
                                 (sb-kernel:system-area-ub8-copy
                                  sap 0 (sb-sys:vector-sap result) size count))
                               (incf size count))
                             :buffer-size (or buffer-size
                                              (max 256
                                                   (min +decode-buffer-size+
                                                        n))))))
      (values (subseq result 0 size) ok))))

(declaim (inline decode-or-error decode-base64 decode-base64url decode-base32
                 decode-base32hex decode-base16 decode-base2msbf
                 decode-base2lsbf decode-z85 decode-base58))

(defun decode-or-error (encoding input)
  (multiple-value-bind (bytes ok) (decode-octets encoding input)
    (unless ok (error 'invalid-input))
    bytes))

(defun decode-base64    (input) (decode-or-error :base64 input))
(defun decode-base64url (input) (decode-or-error :base64url input))
(defun decode-base32    (input) (decode-or-error :base32 input))
(defun decode-base32hex (input) (decode-or-error :base32hex input))
(defun decode-base16    (input) (decode-or-error :base16 input))
(defun decode-base2msbf (input) (decode-or-error :base2msbf input))
(defun decode-base2lsbf (input) (decode-or-error :base2lsbf input))
(defun decode-z85       (input) (decode-or-error :z85 input))
(defun decode-base58    (input) (decode-or-error :base58 input))

(defun open-input (infile)
  (declare (type string infile))
  "A file descriptor for INFILE, `-' being standard input.  Returns NIL and the
errno if the file cannot be opened."
  (if (string= (cstr infile) "-")
      0
      (handler-case (sb-posix:open infile sb-posix:o-rdonly)
        (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e))))))

(defun %byte-output (fd)
  "Return a stream that writes bytes to the descriptor FD."
  (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8)
                            :buffering :full :auto-close nil
                            :name "basenc-out"))

(defun %emit-diag (error-stream errno control &rest args)
  "Emit a diagnostic message, using raw byte stderr output via DIAG-ERRNO when
ERROR-STREAM is *ERROR-OUTPUT* so non-ASCII byte strings are not
double-encoded."
  (declare (type (or null fixnum) errno))
  (if (eq error-stream *error-output*)
      (apply #'diag-errno errno control args)
      (progn
        (format error-stream "~a: " *program-name*)
        (apply #'format error-stream control args)
        (when (and errno (not (zerop errno)))
          (format error-stream ": ~a" (sb-int:strerror errno)))
        (terpri error-stream)
        (ignore-errors (finish-output error-stream)))))

(defun run (config &key (out-fd 1) (error-stream *error-output*))
  "Run basenc according to CONFIG writing output to OUT-FD. Returns exit status
(0 or 1)."
  ;; Raw buffers and boxed words handed to the stream and syscall wrappers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((infile (basenc-config-infile config))
        (type (basenc-config-encoding-type config))
        (fd nil)
        (status 0))
    (multiple-value-bind (opened errno) (open-input infile)
      (unless opened
        (%emit-diag error-stream errno "~a" (quotef-arg infile))
        (return-from run 1))
      (setf fd opened))
    (unwind-protect
         (handler-case
             (cond
               ((basenc-config-decode config)
                (unless (decode-fd fd out-fd type
                                   (basenc-config-ignore-garbage config))
                  (error 'invalid-input)))
               ((eq type :base58)
                (let ((out (if (= out-fd 1)
                               (make-binary-stdout)
                               (%byte-output out-fd))))
                  (run-encode-base58 fd out (basenc-config-wrap-column config))
                  (finish-output out)))
               (t
                (encode-fd type fd out-fd (basenc-config-wrap-column config))))
           (invalid-input (e)
             (%emit-diag error-stream nil "~a" (invalid-input-message e))
             (setf status 1))
           (error (e)
             (%emit-diag error-stream nil "~a" (error-text e))
             (setf status 1)))
      (when (/= fd 0) (ignore-errors (sb-posix:close fd))))
    status))

(defun basenc (infile &key (encoding :base64)
                           base64 base64url base32 base32hex base16
                           base2msbf base2lsbf z85 base58
                           decode ignore-garbage (wrap 76)
                           (mode :basenc) (out-fd 1)
                        (error-stream *error-output*))
  "Encode or decode INFILE (path or \"-\") to OUT-FD with CLI-matching options.
Uses the exact same streaming/SIMD path as CLI RUN and returns 0 or 1."
  (let* ((enc (cond (base64 :base64)
                    (base64url :base64url)
                    (base32 :base32)
                    (base32hex :base32hex)
                    (base16 :base16)
                    (base2msbf :base2msbf)
                    (base2lsbf :base2lsbf)
                    (z85 :z85)
                    (base58 :base58)
                    (t encoding)))
         (cfg (make-basenc-config :mode mode
                                  :decode (not (null decode))
                                  :ignore-garbage (not (null ignore-garbage))
                                  :wrap-column (or wrap 0)
                                  :encoding-type enc
                                  :infile (or infile "-"))))
    (run cfg :out-fd out-fd :error-stream error-stream)))

(declaim (inline base64))
(defun base64 (infile &key decode ignore-garbage (wrap 76)
                           (out-fd 1) (error-stream *error-output*))
  "Base64 encode or decode INFILE (path or \"-\") to OUT-FD."
  (basenc infile :encoding :base64 :mode :base64
                 :decode decode :ignore-garbage ignore-garbage
                 :wrap wrap :out-fd out-fd :error-stream error-stream))

(declaim (inline base32))
(defun base32 (infile &key decode ignore-garbage (wrap 76)
                           (out-fd 1) (error-stream *error-output*))
  "Base32 encode or decode INFILE (path or \"-\") to OUT-FD."
  (basenc infile :encoding :base32 :mode :base32
                 :decode decode :ignore-garbage ignore-garbage
                 :wrap wrap :out-fd out-fd :error-stream error-stream))

;;; driver.cl ends here
