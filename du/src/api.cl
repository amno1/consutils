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

;;; Core du logic: duinfo accumulation, stat/lstat extraction, block-size and
;;; threshold parsing, gnulib human_readable formatting, fnmatch exclusions,
;;; time formatting, and quotearg quoting.

;;; Code:

(in-package :du.api)

(declaim (optimize (speed 3) (safety 1)))


;;; duinfo & stat extraction

(defconstant +time-min+ (- (expt 2 63)))


(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (duinfo (:copier nil))
    (size 0 :type s64)
    (inodes 0 :type (unsigned-byte 62))
    (tmax-sec +time-min+ :type s64)
    (tmax-nsec -1 :type (signed-byte 64))))

(defun duinfo-set (d size sec nsec)
  (setf (duinfo-size d) size
        (duinfo-inodes d) 1
        (duinfo-tmax-sec d) sec
        (duinfo-tmax-nsec d) nsec)
  d)

(defun duinfo-add (dst src)
  ;; Result is a boxed unsigned/signed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (incf (duinfo-size dst) (duinfo-size src))
  (incf (duinfo-inodes dst) (duinfo-inodes src))
  (when (or (< (duinfo-tmax-sec dst) (duinfo-tmax-sec src))
            (and (= (duinfo-tmax-sec dst) (duinfo-tmax-sec src))
                 (< (duinfo-tmax-nsec dst) (duinfo-tmax-nsec src))))
    (setf (duinfo-tmax-sec dst) (duinfo-tmax-sec src)
          (duinfo-tmax-nsec dst) (duinfo-tmax-nsec src)))
  dst)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (stat-info (:copier nil))
    (dev 0 :type u64)
    (ino 0 :type u64)
    (nlink 0 :type u64)
    (mode 0 :type (unsigned-byte 32))
    (size 0 :type s64)
    (blocks 0 :type s64)
    (atime-sec 0 :type s64)
    (atime-nsec 0 :type s64)
    (mtime-sec 0 :type s64)
    (mtime-nsec 0 :type s64)
    (ctime-sec 0 :type s64)
    (ctime-nsec 0 :type s64)
    (is-dir-p nil :type boolean)
    (is-lnk-p nil :type boolean)
    (usable-size-p nil :type boolean)))

(defun %stat-info-from (sap)
  "Return the struct stat at SAP as a STAT-INFO."
  (declare (type sb-sys:system-area-pointer sap))
  ;; Struct fields are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((mode (sb-sys:sap-ref-32 sap 24))
         (type (logand mode #o170000)))
    (make-stat-info
     :dev (sb-sys:sap-ref-64 sap 0)
     :ino (sb-sys:sap-ref-64 sap 8)
     :nlink (sb-sys:sap-ref-64 sap 16)
     :mode mode
     :size (sb-sys:signed-sap-ref-64 sap 48)
     :blocks (sb-sys:signed-sap-ref-64 sap 64)
     :atime-sec (sb-sys:signed-sap-ref-64 sap 72)
     :atime-nsec (sb-sys:signed-sap-ref-64 sap 80)
     :mtime-sec (sb-sys:signed-sap-ref-64 sap 88)
     :mtime-nsec (sb-sys:signed-sap-ref-64 sap 96)
     :ctime-sec (sb-sys:signed-sap-ref-64 sap 104)
     :ctime-nsec (sb-sys:signed-sap-ref-64 sap 112)
     :is-dir-p (= type #o040000)
     :is-lnk-p (= type #o120000)
     :usable-size-p (or (= type #o100000) (= type #o120000)))))

(defun %status-at (dirfd name follow-p)
  "Return the status of NAME in the directory DIRFD, or NIL, leaving the errno."
  (declare (type (signed-byte 32) dirfd)
           (type string name))
  ;; The name is encoded by the foreign call.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((buffer (array sb-alien:unsigned-char
                                       #.+sizeof-stat+)))
    (let ((sap (sb-alien:alien-sap buffer)))
      (and (zerop (%fstatat dirfd name sap
                            (if follow-p 0 +at-symlink-nofollow+)))
           (%stat-info-from sap)))))

(defun stat-entry (path deref-p &optional (dirfd +at-fdcwd+))
  "Stat PATH, relative to the directory DIRFD, following links if DEREF-P.
   Returns (VALUES STAT-INFO 0 NIL) on success,
   (VALUES NIL 0 :DANGLING) for a dangling symlink when DEREF-P is T,
   or (VALUES NIL ERRNO :ERROR) on failure."
  (declare (type (signed-byte 32) dirfd))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((status (%status-at dirfd path deref-p)))
    (if status
        (values status 0 nil)
        (let* ((err (errno))
               (link (and deref-p
                          (= err sb-posix:enoent)
                          (%status-at dirfd path nil))))
          (if (and link (stat-info-is-lnk-p link))
              (values nil 0 :dangling)
              (values nil err :error))))))


;;; Block size, threshold, and human_readable formatting

(defparameter *human-options* '(:autoscale t :si t :base-1024 t)
  "The options of -h.")

(defparameter *si-options* '(:autoscale t :si t :base-1024 nil)
  "The options of --si.")

(defun %c-space-p (c)
  "Return true if C is white space to C's isspace."
  (declare (type character c))
  (or (char= c #\Space) (<= 9 (char-code c) 13)))

(defun %number-start (string signed-p)
  "Return the radix, the first digit and the sign of the number in STRING.

SIGNED-P allows a minus sign.  The radix is NIL if the sign is not allowed."
  (declare (type cstring string))
  (let* ((len (length string))
         (i (or (position-if-not #'%c-space-p string) len))
         (sign (and (< i len) (find (char string i) "+-"))))
    (when sign (incf i))
    (cond ((and (eql sign #\-) (not signed-p)) (values nil 0 nil))
          ((and (< (+ i 2) len)
                (char= (char string i) #\0)
                (char-equal (char string (1+ i)) #\x)
                (digit-char-p (char string (+ i 2)) 16))
           (values 16 (+ i 2) sign))
          ((and (< i len) (char= (char string i) #\0)) (values 8 i sign))
          (t (values 10 i sign)))))

(defun %suffix-scale (string at suffixes)
  "Return the factor of the suffix of STRING at AT and where it ends, or NIL.

SUFFIXES are the letters allowed; a 0 among them allows B and iB after one."
  (declare (type cstring string)
           (type fixnum at)
           (type simple-string suffixes))
  ;; Factors are bignums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((c (char string at))
         (power (case c
                  ((#\k #\K) 1) ((#\M #\m) 2) ((#\G #\g) 3) ((#\T #\t) 4)
                  (#\P 5) (#\E 6) (#\Z 7) (#\Y 8) (#\R 9) (#\Q 10)))
         (next (and (< (1+ at) (length string)) (char string (1+ at))))
         (base 1024)
         (end (1+ at)))
    (cond ((not (find c suffixes)) nil)
          (power
           (when (find #\0 suffixes)
             (cond ((and (eql next #\i)
                         (< (+ at 2) (length string))
                         (char= (char string (+ at 2)) #\B))
                    (setf end (+ at 3)))
                   ((or (eql next #\B) (eql next #\D))
                    (setf base 1000 end (+ at 2)))))
           (values (expt base power) end))
          (t (let ((factor (case c (#\b 512) (#\B 1024) (#\c 1) (#\w 2))))
               (and factor (values factor end)))))))

(defun %xstrtol (string suffixes signed-p)
  "Read the number STRING as gnulib's xstrtol does, with the SUFFIXES.

Returns the value and NIL, or NIL, one of :INVALID, :SUFFIX and :OVERFLOW,
and what number was read.  SIGNED-P says the value is signed."
  (declare (type cstring string)
           (type simple-string suffixes))
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (radix start sign) (%number-start string signed-p)
    (unless radix
      (return-from %xstrtol (values nil :invalid)))
    (let* ((len (length string))
           (end (or (position-if-not (lambda (c) (digit-char-p c radix))
                                     string :start start)
                    len))
           (value (cond ((< start end)
                         (parse-integer string :start start :end end
                                               :radix radix))
                        ((and (plusp len) (find (char string 0) suffixes))
                         (setf end 0)
                         1)
                        (t (return-from %xstrtol (values nil :invalid))))))
      (when (eql sign #\-)
        (setf value (- value)))
      (when (< end len)
        (multiple-value-bind (factor after)
            (%suffix-scale string end suffixes)
          (unless (and factor (= after len))
            (return-from %xstrtol (values nil :suffix value)))
          (setf value (* value factor))))
      (if (if signed-p
              (<= (- (ash 1 63)) value (1- (ash 1 63)))
              (< value (ash 1 64)))
          (values value nil)
          (values nil :overflow (1- (ash 1 64)))))))

(defun default-block-size ()
  (if (sb-ext:posix-getenv "POSIXLY_CORRECT") 512 1024))

(defun %block-size-spec (spec)
  "Return SPEC, or failing that what the environment says, or NIL."
  (let ((given (or spec
                   (sb-ext:posix-getenv "DU_BLOCK_SIZE")
                   (sb-ext:posix-getenv "BLOCK_SIZE")
                   (sb-ext:posix-getenv "BLOCKSIZE"))))
    (and given (cstr given))))

(defun %named-block-size (spec group)
  "Return the options if SPEC abbreviates human-readable or si, else NIL.

GROUP says to group digits."
  (declare (type cstring spec))
  (multiple-value-bind (base-1024 problem)
      (argmatch spec '(("human-readable" . t) ("si" . nil)))
    (unless problem
      (list :autoscale t :si t :base-1024 base-1024 :group group))))

(defun %suffix-options (spec group)
  "Return the printing options of the block size SPEC; GROUP groups digits."
  (declare (type cstring spec))
  ;; A suffix without a number asks for it to be printed.
  (let* ((digit (position-if (lambda (c) (char<= #\0 c #\9)) spec))
         (len (length spec))
         (bare (and (not digit) (plusp len)))
         (b (and bare (char= (char spec (1- len)) #\B))))
    (list :autoscale nil
          :si bare
          :b-suffix b
          :base-1024 (and bare
                          (or (not b)
                              (and (> len 1)
                                   (char= (char spec (- len 2)) #\i))))
          :group group)))

(defun parse-block-size (spec)
  "Parse -B / DU_BLOCK_SIZE / BLOCK_SIZE / BLOCKSIZE spec.

Returns the block size and the printing options, or NIL, NIL, one of
:INVALID, :SUFFIX and :OVERFLOW, and the block size GNU is left with if the
spec came from the environment."
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((spec (%block-size-spec spec)))
    (if (null spec)
        (values (default-block-size) nil)
        (let ((group (and (plusp (length spec))
                          (char= (char spec 0) #\'))))
          (when group
            (setf spec (subseq spec 1)))
          (let ((options (%named-block-size spec group)))
            (if options
                (values 1 options)
                (multiple-value-bind (value problem partial)
                    (%xstrtol spec "eEgGkKmMpPtTyYzZ0" nil)
                  (cond ((eql (or value partial) 0)
                         (values nil nil :invalid (default-block-size)))
                        (problem
                         (values nil nil problem
                                 (or partial (default-block-size))))
                        (t (values value
                                   (%suffix-options spec group)))))))))))

(defun parse-threshold (spec)
  "Parse -t / --threshold=SIZE.

Returns an integer or :NEG-ZERO for \"-0\", or NIL and :INVALID, :SUFFIX or
:OVERFLOW."
  ;; Thresholds are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (multiple-value-bind (value problem)
        (%xstrtol spec "kKmMGTPEZYRQ0" t)
      (cond (problem (values nil problem))
            ((and (zerop value) (char= (char spec 0) #\-)) :neg-zero)
            (t value)))))

(defun parse-depth (spec)
  "Return the depth --max-depth=SPEC asks for, or NIL if it is none."
  ;; Depths are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (let ((value (%xstrtol spec "" t)))
      (and value (>= value 0) value))))

(defparameter *power-letters* " KMGTPEZYRQ")

(defun %rounding (remainder divisor)
  "Classify REMAINDER, twice what is left over, against half of DIVISOR.

Returns 0 for exact, 1 below half, 2 for half and 3 above."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((< remainder divisor) (if (plusp remainder) 1 0))
        ((= remainder divisor) 2)
        (t 3)))

(defun %scale-down (amount tenths rounding base)
  "Divide by BASE once; return the new amount, tenths and rounding."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((r10 (+ (* (mod amount base) 10) tenths))
         (r2 (+ (* (mod r10 base) 2) (ash rounding -1))))
    (values (floor amount base)
            (floor r10 base)
            (cond ((< r2 base) (if (plusp (+ r2 rounding)) 1 0))
                  (t (+ 2 (if (< base (+ r2 rounding)) 1 0)))))))

(defun %round-to-tenth (amount tenths rounding)
  "Round up the tenth of AMOUNT, which is below 10.

Returns the amount, the tenths and rounding still pending, and the tenths to
print, or NIL for none."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (plusp rounding)
    (incf tenths)
    (setf rounding 0)
    (when (= tenths 10)
      (incf amount)
      (setf tenths 0)))
  (if (< amount 10)
      (values amount 0 0 tenths)
      (values amount tenths rounding nil)))

(defun %autoscale (amount tenths rounding base)
  "Divide by BASE until AMOUNT is below it.

Returns the amount, tenths, rounding, exponent and the tenths to print."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (> base amount)
      (values amount tenths rounding 0 nil)
      (let ((exponent 0)
            (limit (1- (length *power-letters*))))
        (loop do (multiple-value-setq (amount tenths rounding)
                   (%scale-down amount tenths rounding base))
                 (incf exponent)
              while (and (<= base amount) (< exponent limit)))
        (if (< amount 10)
            (multiple-value-bind (amount tenths rounding shown)
                (%round-to-tenth amount tenths rounding)
              (values amount tenths rounding exponent shown))
            (values amount tenths rounding exponent nil)))))

(defun %block-exponent (block-size base)
  "Return the power of BASE that BLOCK-SIZE reaches."
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with limit = (1- (length *power-letters*))
        with exponent = 0
        with power = 1
        while (< power block-size)
        do (setf power (* power base))
           (incf exponent)
        until (= exponent limit)
        finally (return exponent)))

(defun %write-suffix (out exponent opts)
  "Write to OUT the unit suffix of EXPONENT, as OPTS asks."
  ;; Options come as a property list.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((base-1024 (getf opts :base-1024)))
    (when (plusp exponent)
      (write-char (if (and (not base-1024) (= exponent 1))
                      #\k
                      (char *power-letters* exponent))
                  out))
    (when (getf opts :b-suffix)
      (when (and base-1024 (plusp exponent))
        (write-char #\i out))
      (write-char #\B out))))

(defun %write-amount (amount shown-tenths exponent opts block-size)
  "Return the text of AMOUNT with SHOWN-TENTHS and its suffix.

EXPONENT is -1 if the amount was not scaled."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-output-to-string (out)
    (write-string (princ-to-string amount) out)
    (when shown-tenths
      (format out ".~d" shown-tenths))
    (when (getf opts :si)
      (%write-suffix out
                     (if (< exponent 0)
                         (%block-exponent
                          block-size (if (getf opts :base-1024) 1024 1000))
                         exponent)
                     opts))))

(defun human-readable (n opts to-block-size)
  "Convert byte/inode count N to human-readable string (gnulib human_ceiling)."
  ;; Counts are arbitrary-precision integers: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((autoscale (getf opts :autoscale))
         (base (if (getf opts :base-1024) 1024 1000))
         (divisor (max 1 to-block-size))
         (r10 (* (mod n divisor) 10))
         (amount (floor n divisor))
         (tenths (floor r10 divisor))
         (rounding (%rounding (* (mod r10 divisor) 2) divisor))
         (exponent -1)
         (shown nil))
    (when autoscale
      (multiple-value-setq (amount tenths rounding exponent shown)
        (%autoscale amount tenths rounding base)))
    (when (plusp (+ tenths rounding))
      (incf amount)
      (when (and autoscale
                 (= amount base)
                 (< exponent (1- (length *power-letters*))))
        (incf exponent)
        (setf shown 0
              amount 1)))
    (%write-amount amount shown exponent opts to-block-size)))


;;; Exclude patterns (fnmatch) and Time formatting

(defun %c-bytes (string)
  "Return the bytes of the name STRING, ended by a NUL."
  (declare (type string string))
  ;; The vector is of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((octets (system-octets string))
         (n (length octets)))
    (replace (make-array (1+ n) :element-type '(unsigned-byte 8)
                                :initial-element 0)
             octets)))

(defun %matches-tail-p (pattern path)
  "Return true if PATTERN matches PATH from its start or after a slash.

Both are bytes ended by a NUL."
  (declare (type (simple-array (unsigned-byte 8) (*)) pattern path))
  ;; Pointers into the vectors are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:with-pinned-objects (pattern path)
    (let ((p (sb-sys:vector-sap pattern))
          (s (sb-sys:vector-sap path)))
      (or (zerop (%fnmatch p s 0))
          (loop for i fixnum from 0 below (1- (length path))
                thereis (and (= (aref path i) 47)
                             (/= (aref path (1+ i)) 47)
                             (zerop (%fnmatch p (sb-sys:sap+ s (1+ i))
                                              0))))))))

(defun %excluded-p (patterns path)
  "Return true if one of PATTERNS, as %C-BYTES makes them, matches PATH."
  (declare (type list patterns)
           (type string path))
  (and patterns
       (let ((bytes (%c-bytes path)))
         (loop for pattern in patterns
               thereis (%matches-tail-p pattern bytes)))))

(defun excluded-file-name-p (patterns path)
  "Return T if one of the wildcard PATTERNS matches PATH or a tail of it."
  (with-cstrings (path)
    (and (%excluded-p (mapcar #'%c-bytes patterns) path) t)))

(defparameter *time-style-args*
  '(("full-iso" . "%Y-%m-%d %H:%M:%S.%N %z")
    ("long-iso" . "%Y-%m-%d %H:%M")
    ("iso"      . "%Y-%m-%d")))

(defun time-style-format (style)
  "Return the format of the time style STYLE, which is +FORMAT or a name that
may be abbreviated, or NIL and what is wrong with it."
  (declare (type string style))
  (with-cstrings (style)
    (if (and (plusp (length style)) (char= (char style 0) #\+))
        (values (subseq style 1) nil)
        (argmatch style *time-style-args*))))

(defun finish-du-config (config)
  "Apply to CONFIG what --summarize and --inodes imply, and return it."
  (declare (type du-config config))
  (when (du-config-summarize config)
    (setf (du-config-max-depth config) 0))
  (when (du-config-inodes config)
    (setf (du-config-block-size config) 1))
  config)

(defun %format-local-time (format sec nsec)
  "Return the local time (SEC, NSEC) as FORMAT says; TZSET must have run."
  (declare (type cstring format))
  ;; The times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((time (array sb-alien:long 1))
                        (tm (array sb-alien:unsigned-char #.+sizeof-tm+)))
    (let ((tm-sap (sb-alien:alien-sap tm)))
      (setf (sb-alien:deref time 0) sec)
      (if (sb-sys:sap= (%localtime-r (sb-alien:alien-sap time) tm-sap)
                       (sb-sys:int-sap 0))
          (princ-to-string sec)
          (with-output-to-string (out)
            (write-time-format out format tm-sap sec nsec))))))

(defun format-time (format sec nsec)
  "Format (SEC, NSEC) for --time using FORMAT, a format of date."
  ;; The times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (format)
    (%tzset)
    (%format-local-time format sec nsec)))

;;; api.cl ends here
