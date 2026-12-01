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

;;; Value representation, locale-aware multibyte string operations,
;;; glibc regex matching, and recursive-descent evaluator for expr.

;;; Code:

(in-package :expr.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Values and coercions

(defstruct (expr-value (:copier nil))
  (type :str :type (member :int :str))
  (int 0 :type integer)
  (str "" :type string))

(defun make-int-value (n)
  (make-expr-value :type :int :int n))

(defun make-str-value (s)
  (make-expr-value :type :str :str s))

(defun looks-like-integer-p (str)
  "Return T if STR takes the form of an optional '-' followed by 1+ ASCII
digits."
  (with-cstrings (str)
    (let* ((len (length str))
           (start (if (and (plusp len) (char= (char str 0) #\-)) 1 0)))
      (and (< start len)
           (loop for i from start below len
                 for c = (char str i)
                 always (and (char>= c #\0) (char<= c #\9)))))))

(defun expr-value-null-p (v)
  "Return T if V is empty string, all-zero string, \"-0...\", or integer 0."
  (ecase (expr-value-type v)
    (:int (zerop (expr-value-int v)))
    (:str
     (let* ((s (cstr (expr-value-str v)))
            (len (length s)))
       (if (zerop len)
           t
           (let ((start (if (char= (char s 0) #\-) 1 0)))
             (and (< start len)
                  (loop for i from start below len
                        always (char= (char s i) #\0)))))))))

(defun expr-value-to-string (v)
  "Return the string representation of V (mutating V to :STR)."
  (when (eq (expr-value-type v) :int)
    (setf (expr-value-str v) (write-to-string (expr-value-int v) :base 10)
          (expr-value-type v) :str))
  (expr-value-str v))

(defun expr-value-to-int (v)
  "Coerce V to integer; returns integer on success or NIL on failure."
  (ecase (expr-value-type v)
    (:int (expr-value-int v))
    (:str
     (let ((s (expr-value-str v)))
       (when (looks-like-integer-p s)
         (let ((n (parse-integer s)))
           (setf (expr-value-int v) n
                 (expr-value-type v) :int)
           n))))))


;;; Multibyte character scanning (mcel-compatible)

(defun %scan-unit (octets sap offset len mb-cur-max pwc-sap ps-sap)
  "Scan one character or encoding-error unit from OCTETS at OFFSET.
Returns (values kind val byte-len), where kind is :CH or :ERR."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((b (aref octets offset)))
    (cond
      ((or (< b 128) (<= mb-cur-max 1))
       (values :ch b 1))
      (t
       (setf (sb-sys:sap-ref-64 ps-sap 0) 0)
       (let ((r (%mbrtowc pwc-sap
                          (sb-sys:sap+ sap offset)
                          (- len offset)
                          ps-sap)))
         ;; (size_t)-1 and (size_t)-2 have top bit set
         (cond
           ((>= r (ash 1 63))
            (values :err b 1))
           ((zerop r)
            (values :ch 0 1))
           (t
            (values :ch (sb-sys:sap-ref-32 pwc-sap 0) r))))))))

(defun mbs-len (str)
  "Return logical character count of STR honoring current LC_CTYPE."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let ((mb-cur-max (%mb-cur-max))
          (len (length str)))
      (if (<= mb-cur-max 1)
          len
          (let ((octets (string-bytes str))
                (wc-buf (make-array 4 :element-type '(unsigned-byte 8)
                                    :initial-element 0))
                (ps-buf (make-array 8 :element-type '(unsigned-byte 8)
                                    :initial-element 0))
                (count 0)
                (off 0))
            (sb-sys:with-pinned-objects (octets wc-buf ps-buf)
              (let ((sap (sb-sys:vector-sap octets))
                    (wc-sap (sb-sys:vector-sap wc-buf))
                    (ps-sap (sb-sys:vector-sap ps-buf)))
                (loop while (< off len)
                      do (multiple-value-bind (k v step)
                             (%scan-unit octets sap off len mb-cur-max wc-sap
                                         ps-sap)
                           (declare (ignore k v))
                           (incf count)
                           (incf off step)))))
            count)))))

(defun mbs-logical-cspn (str accept)
  "1-based logical character index in STR of first char matching any in ACCEPT,
or 0."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (when (zerop (length accept))
      (return-from mbs-logical-cspn 0))
    (let ((mb-cur-max (%mb-cur-max))
          (slen (length str))
          (alen (length accept)))
      (if (<= mb-cur-max 1)
          (loop for i from 0 below slen
                for ch = (char str i)
                when (position ch accept :test #'char=)
                  return (1+ i)
                finally (return 0))
          (let ((soct (string-bytes str))
                (aoct (string-bytes accept))
                (wc-buf (make-array 4 :element-type '(unsigned-byte 8)
                                    :initial-element 0))
                (ps-buf (make-array 8 :element-type '(unsigned-byte 8)
                                    :initial-element 0))
                (aunits nil))
            (sb-sys:with-pinned-objects (soct aoct wc-buf ps-buf)
              (let ((ssap (sb-sys:vector-sap soct))
                    (asap (sb-sys:vector-sap aoct))
                    (wc-sap (sb-sys:vector-sap wc-buf))
                    (ps-sap (sb-sys:vector-sap ps-buf)))
                ;; Collect logical units of ACCEPT
                (loop with off = 0
                      while (< off alen)
                      do (multiple-value-bind (k v step)
                             (%scan-unit aoct asap off alen mb-cur-max wc-sap
                                         ps-sap)
                           (push (cons k v) aunits)
                           (incf off step)))
                ;; Scan STR for first matching unit
                (loop with off = 0
                      with idx = 0
                      while (< off slen)
                      do (incf idx)
                         (multiple-value-bind (k v step)
                             (%scan-unit soct ssap off slen mb-cur-max wc-sap
                                         ps-sap)
                           (when (loop for (ak . av) in aunits
                                       thereis (and (eq k ak) (= v av)))
                             (return-from mbs-logical-cspn idx))
                           (incf off step)))
                0)))))))

(defun mbs-logical-substr (str pos len)
  "Extract substring of STR starting at 1-based POS for LEN logical chars."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (when (or (<= pos 0) (< len 0) (zerop len))
      (return-from mbs-logical-substr ""))
    (let ((mb-cur-max (%mb-cur-max))
          (slen (length str)))
      (if (<= mb-cur-max 1)
          (let* ((llen slen)
                 (vlen (if (<= pos llen)
                           (min len (1+ (- llen pos)))
                           0)))
            (if (zerop vlen)
                ""
                (subseq str (1- pos) (+ (1- pos) vlen))))
          (let ((llen (mbs-len str)))
            (when (> pos llen)
              (return-from mbs-logical-substr ""))
            (let* ((vlen (min len (1+ (- llen pos))))
                   (soct (string-bytes str))
                   (wc-buf (make-array 4 :element-type '(unsigned-byte 8)
                                       :initial-element 0))
                   (ps-buf (make-array 8 :element-type '(unsigned-byte 8)
                                       :initial-element 0))
                   (substart 0)
                   (sublen 0))
              (sb-sys:with-pinned-objects (soct wc-buf ps-buf)
                (let ((ssap (sb-sys:vector-sap soct))
                      (wc-sap (sb-sys:vector-sap wc-buf))
                      (ps-sap (sb-sys:vector-sap ps-buf)))
                  (loop with off = 0
                        for idx from 1
                        while (and (< off slen) (plusp vlen))
                        do (multiple-value-bind (k v step)
                               (%scan-unit soct ssap off slen mb-cur-max wc-sap
                                           ps-sap)
                             (declare (ignore k v))
                             (when (<= pos idx)
                               (when (= pos idx)
                                 (setf substart off))
                               (decf vlen)
                               (incf sublen step))
                             (incf off step)))))
              (byte-string soct substart (+ substart sublen))))))))

(defun mbs-offset-to-chars (str ofs)
  "Count logical characters in STR within the first OFS bytes."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let ((mb-cur-max (%mb-cur-max))
          (slen (length str)))
      (if (<= mb-cur-max 1)
          (min ofs slen)
          (let ((soct (string-bytes str))
                (wc-buf (make-array 4 :element-type '(unsigned-byte 8)
                                    :initial-element 0))
                (ps-buf (make-array 8 :element-type '(unsigned-byte 8)
                                    :initial-element 0))
                (count 0))
            (sb-sys:with-pinned-objects (soct wc-buf ps-buf)
              (let ((ssap (sb-sys:vector-sap soct))
                    (wc-sap (sb-sys:vector-sap wc-buf))
                    (ps-sap (sb-sys:vector-sap ps-buf)))
                (loop with d = 0
                      while (and (< d ofs) (< d slen))
                      do (multiple-value-bind (k v step)
                             (%scan-unit soct ssap d slen mb-cur-max wc-sap
                                         ps-sap)
                           (declare (ignore k v))
                           (incf count)
                           (incf d step)))))
            count)))))


;;; String collation & regex match

(defun expr-strcoll (s1 s2)
  "Compare byte-strings S1 and S2 via strcoll; exits 2 on collation error."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-c-bytes (p1 l1 s1)
    (declare (ignore l1))
    (with-c-bytes (p2 l2 s2)
      (declare (ignore l2))
      (clear-errno)
      (let ((cmp (%strcoll p1 p2))
            (err (errno)))
        (unless (zerop err)
          (diag-errno err "string comparison failed")
          (diag "set LC_ALL='C' to work around the problem")
          (expr-die +exit-invalid+ "the strings compared were ~a and ~a"
                    (quote-arg s1) (quote-arg s2)))
        cmp))))

(defun %compile-expr-regex (pat buf-sap fastmap-sap)
  "Compile POSIX BRE pattern PAT into BUF-SAP using FASTMAP-SAP; returns T."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (sb-sys:sap-ref-64 buf-sap 32) (sb-sys:sap-int fastmap-sap)
        %re-syntax-options +expr-re-syntax+)
  (with-c-bytes (pat-sap pat-len pat)
    (let ((err (%re-compile-pattern pat-sap pat-len buf-sap)))
      (when err
        (expr-die +exit-invalid+ "~a" err))))
  ;; Clear newline_anchor bit (byte 56 bit 7)
  (setf (sb-sys:sap-ref-8 buf-sap 56)
        (logand (sb-sys:sap-ref-8 buf-sap 56) #x7f))
  t)

(defun %match-value (s re-nsub matchlen err regs-sap)
  "Convert an %re-match result into an EXPR-VALUE or report a match error."
  ;; Subregister pointers live in pinned REGS-SAP raw memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (< matchlen -1)
    (diag-errno (if (= matchlen -2) err sb-posix:eoverflow)
                "error in regular expression matcher")
    (maybe-exit +exit-failure+))
  (when (zerop re-nsub)
    (return-from %match-value
      (make-int-value
       (if (minusp matchlen) 0 (mbs-offset-to-chars s matchlen)))))
  (when (minusp matchlen)
    (return-from %match-value (make-str-value "")))
  (let* ((start-arr (sb-sys:int-sap (sb-sys:sap-ref-64 regs-sap 8)))
         (end-arr (sb-sys:int-sap (sb-sys:sap-ref-64 regs-sap 16)))
         (s1 (sb-sys:signed-sap-ref-32 start-arr 4))
         (e1 (sb-sys:signed-sap-ref-32 end-arr 4)))
    (make-str-value (if (minusp e1) "" (subseq s s1 e1)))))

(defun %free-regex-state (buf-sap regs-sap compiled)
  "Free glibc re_registers arrays and compiled pattern buffer if initialized."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (plusp (sb-sys:sap-ref-32 regs-sap 0))
    (let ((start-ptr (sb-sys:sap-ref-64 regs-sap 8))
          (end-ptr (sb-sys:sap-ref-64 regs-sap 16)))
      (unless (zerop start-ptr) (%free (sb-sys:int-sap start-ptr)))
      (unless (zerop end-ptr) (%free (sb-sys:int-sap end-ptr)))))
  (when compiled
    (setf (sb-sys:sap-ref-64 buf-sap 32) 0)
    (%regfree buf-sap)))

(defun expr-match (lhs rhs)
  "Evaluate `LHS : RHS' (anchored POSIX BRE match). Returns an EXPR-VALUE."
  ;; Multibyte conversion works on pinned buffers through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((s (expr-value-to-string lhs))
        (pat (expr-value-to-string rhs))
        (re-buf (make-array +re-pattern-buffer-size+
                            :element-type '(unsigned-byte 8)
                            :initial-element 0))
        (regs-buf (make-array +re-registers-size+
                              :element-type '(unsigned-byte 8)
                              :initial-element 0))
        (fastmap
         (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
        (compiled nil))
    (sb-sys:with-pinned-objects (re-buf regs-buf fastmap)
      (let ((buf-sap (sb-sys:vector-sap re-buf))
            (regs-sap (sb-sys:vector-sap regs-buf)))
        (unwind-protect
             (progn
               (setf compiled (%compile-expr-regex pat buf-sap
                                                   (sb-sys:vector-sap fastmap)))
               (with-c-bytes (str-sap str-len s)
                 (clear-errno)
                 (%match-value s
                               (sb-sys:sap-ref-64 buf-sap 48)
                               (%re-match buf-sap str-sap str-len 0 regs-sap)
                               (errno)
                               regs-sap)))
          (%free-regex-state buf-sap regs-sap compiled))))))


;;; Recursive-descent parser & evaluator

(defvar *tokens* nil)
(defvar *prev-token* nil)

(defun %nomore-args-p ()
  (null *tokens*))

(defun %next-arg-p (target)
  (when (and *tokens* (string= (cstr (first *tokens*)) (cstr target)))
    (setf *prev-token* (pop *tokens*))
    t))

(defun %consume-arg ()
  (let ((tok (pop *tokens*)))
    (setf *prev-token* tok)
    tok))

(defun %require-more-args ()
  (when (%nomore-args-p)
    (expr-die +exit-invalid+ "syntax error: missing argument after ~a"
              (quote-arg *prev-token*))))

(defun %eval7 (evaluate)
  (%require-more-args)
  (cond
    ((%next-arg-p "(")
     (let ((v (%eval0 evaluate)))
       (when (%nomore-args-p)
         (expr-die +exit-invalid+ "syntax error: expecting ')' after ~a"
                   (quote-arg *prev-token*)))
       (unless (%next-arg-p ")")
         (expr-die +exit-invalid+ "syntax error: expecting ')' instead of ~a"
                   (quote-arg (first *tokens*))))
       v))
    ((%next-arg-p ")")
     (expr-die +exit-invalid+ "syntax error: unexpected ')'"))
    (t
     (make-str-value (%consume-arg)))))

(defun %eval6 (evaluate)
  ;; expr arithmetic is on arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((%next-arg-p "+")
     (%require-more-args)
     (make-str-value (%consume-arg)))
    ((%next-arg-p "length")
     (let* ((r (%eval6 evaluate))
            (s (expr-value-to-string r)))
       (make-int-value (mbs-len s))))
    ((%next-arg-p "match")
     (let ((l (%eval6 evaluate))
           (r (%eval6 evaluate)))
       (if evaluate
           (expr-match l r)
           l)))
    ((%next-arg-p "index")
     (let* ((l (%eval6 evaluate))
            (r (%eval6 evaluate))
            (s1 (expr-value-to-string l))
            (s2 (expr-value-to-string r)))
       (make-int-value (mbs-logical-cspn s1 s2))))
    ((%next-arg-p "substr")
     (let* ((l (%eval6 evaluate))
            (i1 (%eval6 evaluate))
            (i2 (%eval6 evaluate))
            (s (expr-value-to-string l))
            (pos (expr-value-to-int i1))
            (len (expr-value-to-int i2)))
       (if (and pos len)
           (make-str-value (mbs-logical-substr s pos len))
           (make-str-value ""))))
    (t
     (%eval7 evaluate))))

(defun %eval-int-op (op l r)
  "Apply binary integer operator OP (:PLUS, :MINUS, :MUL, :DIV, :MOD) to L and
R."
  ;; expr arithmetic is on arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((li (expr-value-to-int l))
        (ri (expr-value-to-int r)))
    (unless (and li ri)
      (expr-die +exit-invalid+ "non-integer argument"))
    (when (and (member op '(:div :mod)) (zerop ri))
      (expr-die +exit-invalid+ "division by zero"))
    (make-int-value
     (ecase op
       (:plus (+ li ri))
       (:minus (- li ri))
       (:mul (* li ri))
       (:div (nth-value 0 (truncate li ri)))
       (:mod (nth-value 1 (truncate li ri)))))))

(defun %eval-cmp-op (op l r)
  "Compare L and R numerically if both look like integers, else via strcoll."
  ;; Integer comparisons use arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((s1 (expr-value-to-string l))
         (s2 (expr-value-to-string r))
         (cmp (if (and (looks-like-integer-p s1)
                       (looks-like-integer-p s2))
                  (let ((n1 (parse-integer s1))
                        (n2 (parse-integer s2)))
                    (cond ((< n1 n2) -1)
                          ((> n1 n2) 1)
                          (t 0)))
                  (expr-strcoll s1 s2))))
    (ecase op
      (:lt (< cmp 0))
      (:le (<= cmp 0))
      (:eq (= cmp 0))
      (:ne (/= cmp 0))
      (:ge (>= cmp 0))
      (:gt (> cmp 0)))))

(defun %eval5 (evaluate)
  (loop with l = (%eval6 evaluate)
        while (%next-arg-p ":")
        do (let ((r (%eval6 evaluate)))
             (when evaluate
               (setf l (expr-match l r))))
        finally (return l)))

(defun %eval4 (evaluate)
  (loop with l = (%eval5 evaluate)
        for op = (cond ((%next-arg-p "*") :mul)
                       ((%next-arg-p "/") :div)
                       ((%next-arg-p "%") :mod))
        while op
        do (let ((r (%eval5 evaluate)))
             (when evaluate
               (setf l (%eval-int-op op l r))))
        finally (return l)))

(defun %eval3 (evaluate)
  (loop with l = (%eval4 evaluate)
        for op = (cond ((%next-arg-p "+") :plus)
                       ((%next-arg-p "-") :minus))
        while op
        do (let ((r (%eval4 evaluate)))
             (when evaluate
               (setf l (%eval-int-op op l r))))
        finally (return l)))

(defun %eval2 (evaluate)
  (loop with l = (%eval3 evaluate)
        for op = (cond ((%next-arg-p "<") :lt)
                       ((%next-arg-p "<=") :le)
                       ((or (%next-arg-p "=") (%next-arg-p "==")) :eq)
                       ((%next-arg-p "!=") :ne)
                       ((%next-arg-p ">=") :ge)
                       ((%next-arg-p ">") :gt))
        while op
        do (let ((r (%eval3 evaluate)))
             (setf l (make-int-value
                      (if (and evaluate (%eval-cmp-op op l r)) 1 0))))
        finally (return l)))

(defun %eval1 (evaluate)
  (loop with l = (%eval2 evaluate)
        while (%next-arg-p "&")
        do (let ((r (%eval2 (and evaluate (not (expr-value-null-p l))))))
             (when (or (expr-value-null-p l)
                       (expr-value-null-p r))
               (setf l (make-int-value 0))))
        finally (return l)))

(defun %eval0 (evaluate)
  (loop with l = (%eval1 evaluate)
        while (%next-arg-p "|")
        do (let ((r (%eval1 (and evaluate (expr-value-null-p l)))))
             (when (expr-value-null-p l)
               (setf l (if (expr-value-null-p r)
                           (make-int-value 0)
                           r))))
        finally (return l)))

(defun evaluate-expr (tokens)
  "Evaluate token list TOKENS according to GNU expr rules. Returns EXPR-VALUE."
  (%setlocale +lc-all+ "")
  (let ((*tokens* tokens)
        (*prev-token* nil))
    (let ((v (%eval0 t)))
      (unless (%nomore-args-p)
        (expr-die +exit-invalid+ "syntax error: unexpected argument ~a"
                  (quote-arg (first *tokens*))))
      v)))

;;; api.cl ends here
