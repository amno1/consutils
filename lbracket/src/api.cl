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

;;; Expression evaluator for `[` / `test`, faithful to GNU coreutils test.c.

;;; Code:

(in-package :lbracket.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +int-max+ 2147483647)

(defun %syntax-error (control &rest args)
  (apply #'diag control args)
  (maybe-exit +exit-failure+))


;;; Stat helpers & file predicates

(deftype stat-buf () `(simple-array (unsigned-byte 8)
                                    (,+sizeof-stat+)))

(declaim (inline %stat-buf %call-stat
                 %st-dev %st-ino %st-mode %st-uid %st-gid %st-size
                 %st-asec %st-ansec %st-msec %st-mnsec
                 %timespec-cmp %get-mtime %same-file-p
                 %file-type-p %mode-bit-p %access-ok-p
                 %same-owner-p %same-group-p %modified-since-read-p
                 %nonempty-file-p %valid-unary-char-p)
         (ftype (function () (values stat-buf)) %stat-buf)
         (ftype (function (cstring stat-buf &optional boolean) (values boolean))
                %call-stat)
         (ftype (function (stat-buf) (values (unsigned-byte 64))) %st-dev
                %st-ino)
         (ftype (function (stat-buf) (values (unsigned-byte 32))) %st-mode
                %st-uid %st-gid)
         (ftype (function (stat-buf) (values (signed-byte 64)))
                %st-size %st-asec %st-ansec %st-msec %st-mnsec)
         (ftype (function (cstring stat-buf)
                          (values (signed-byte 64) (signed-byte 64) boolean))
                %get-mtime)
         (ftype (function (cstring stat-buf (unsigned-byte 32) &optional
                                   boolean) (values boolean))
                %file-type-p)
         (ftype
          (function (cstring stat-buf (unsigned-byte 32)) (values boolean))
          %mode-bit-p)
         (ftype (function (cstring (signed-byte 32)) (values boolean))
                %access-ok-p))

(defun %stat-buf ()
  (make-array +sizeof-stat+ :element-type '(unsigned-byte 8)
              :initial-element 0))

(defun %call-stat (path buf &optional (follow-p t))
  (declare (type cstring path)
           (type stat-buf buf))
  (sb-sys:with-pinned-objects (buf)
    (clear-errno)
    (let ((sap (sb-sys:vector-sap buf)))
      (= (if follow-p (%stat path sap) (%lstat path sap)) 0))))

(defun %st-mode (b)
  (declare (type stat-buf b))
  (sb-sys:with-pinned-objects (b) (sb-sys:sap-ref-32 (sb-sys:vector-sap b) 24)))
(defun %st-uid (b)
  (declare (type stat-buf b))
  (sb-sys:with-pinned-objects (b) (sb-sys:sap-ref-32 (sb-sys:vector-sap b) 28)))
(defun %st-gid (b)
  (declare (type stat-buf b))
  (sb-sys:with-pinned-objects (b) (sb-sys:sap-ref-32 (sb-sys:vector-sap b) 32)))

;; 64-bit stat(2) fields exceed fixnum width when compiled out-of-line.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defun %st-dev (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:sap-ref-64 (sb-sys:vector-sap b) 0)))
  (defun %st-ino (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:sap-ref-64 (sb-sys:vector-sap b) 8)))
  (defun %st-size (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:signed-sap-ref-64 (sb-sys:vector-sap b) 48)))
  (defun %st-asec (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:signed-sap-ref-64 (sb-sys:vector-sap b) 72)))
  (defun %st-ansec (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:signed-sap-ref-64 (sb-sys:vector-sap b) 80)))
  (defun %st-msec (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:signed-sap-ref-64 (sb-sys:vector-sap b) 88)))
  (defun %st-mnsec (b)
    (declare (type stat-buf b))
    (sb-sys:with-pinned-objects (b)
      (sb-sys:signed-sap-ref-64 (sb-sys:vector-sap b) 96))))

(defun %timespec-cmp (s1 n1 s2 n2)
  (declare (type (signed-byte 64) s1 n1 s2 n2))
  (cond ((< s1 s2) -1)
        ((> s1 s2) 1)
        ((< n1 n2) -1)
        ((> n1 n2) 1)
        (t 0)))

(defun %get-mtime (path buf)
  (if (%call-stat path buf)
      (values (%st-msec buf) (%st-mnsec buf) t)
      (values (- (ash 1 63)) -1 nil)))

(defun %same-file-p (p1 p2 b1 b2)
  (and (%call-stat p1 b1)
       (%call-stat p2 b2)
       (= (%st-ino b1) (%st-ino b2))
       (= (%st-dev b1) (%st-dev b2))))

(defun %file-type-p (path buf ftype &optional (follow-p t))
  (declare (type (unsigned-byte 32) ftype))
  (and (%call-stat path buf follow-p)
       (= (logand (%st-mode buf) +s-ifmt+) ftype)))

(defun %mode-bit-p (path buf bit)
  (declare (type (unsigned-byte 32) bit))
  (and (%call-stat path buf)
       (plusp (logand (%st-mode buf) bit))))

(defun %access-ok-p (path mode)
  (declare (type (signed-byte 32) mode))
  (clear-errno)
  (= (%euidaccess path mode) 0))

(defun %same-owner-p (path buf)
  (when (%call-stat path buf)
    (clear-errno)
    (let ((euid (%geteuid))
          (err (errno)))
      (and (not (and (= euid #xffffffff) (not (zerop err))))
           (= euid (%st-uid buf))))))

(defun %same-group-p (path buf)
  (when (%call-stat path buf)
    (= (sb-posix:getegid) (%st-gid buf))))

(defun %modified-since-read-p (path buf)
  (when (%call-stat path buf)
    (> (%timespec-cmp (%st-msec buf) (%st-mnsec buf)
                      (%st-asec buf) (%st-ansec buf))
       0)))

(defun %nonempty-file-p (path buf)
  (and (%call-stat path buf)
       (> (%st-size buf) 0)))

(defun %valid-unary-char-p (c)
  (declare (type character c))
  (case c
    ((#\e #\r #\w #\x #\N #\O #\G #\f #\d #\s #\S #\c #\b #\p #\L #\h #\u #\g
          #\k #\t #\n #\z) t)))


;;; Integer & operator parsing

(defun %find-int (string)
  "Validate STRING as an integer with optional blanks and sign; return Lisp
integer."
  ;; Integer operands of test are arbitrary-precision.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (string)
    (let* ((len (length string))
           (i (or (position-if-not #'c-isspace-p string) len))
           (neg nil))
      (when (< i len)
        (cond ((char= (char string i) #\+) (incf i))
              ((char= (char string i) #\-) (setf neg t) (incf i))))
      (let* ((dstart i)
             (dend
              (or (position-if-not #'c-isdigit-p string :start dstart) len))
             (tail (or (position-if-not #'c-isspace-p string :start dend) len)))
        (unless (and (> dend dstart) (= tail len))
          (%syntax-error "invalid integer ~a" (quote-arg string)))
        (let ((val (parse-integer string :start dstart :end dend)))
          (if neg (- val) val))))))

(defun %binop (s)
  (with-cstrings (s)
    (cond ((string= s "=")   :eq-str)
          ((string= s "==")  :eq-str)
          ((string= s "!=")  :ne-str)
          ((string= s ">")   :gt-str)
          ((string= s "<")   :lt-str)
          ((string= s "-eq") :eq)
          ((string= s "-ne") :ne)
          ((string= s "-lt") :lt)
          ((string= s "-le") :le)
          ((string= s "-gt") :gt)
          ((string= s "-ge") :ge)
          ((string= s "-ot") :ot)
          ((string= s "-nt") :nt)
          ((string= s "-ef") :ef)
          (t nil))))


;;; Recursive-descent POSIX test evaluator (mirroring test.c statefully)

(defstruct (test-state (:copier nil)
                       (:constructor %make-test-state (args argc b1 b2)))
  (args #() :type simple-vector :read-only t)
  (argc 0 :type fixnum :read-only t)
  (pos 0 :type fixnum)
  (b1 (%stat-buf) :type stat-buf :read-only t)
  (b2 (%stat-buf) :type stat-buf :read-only t))

(declaim (inline %arg %beyond %advance %unary-advance %one-argument
                 %eval-int-cmp %eval-unary-flag %unary-operator
                 %two-arguments %count-paren-args %eval-binary-op)
         (ftype (function (test-state fixnum) (values cstring &optional)) %arg)
         (ftype (function (test-state) nil) %beyond)
         (ftype (function (test-state t) (values fixnum &optional)) %advance)
         (ftype (function (test-state) (values fixnum &optional)) %unary-advance
                %count-paren-args)
         (ftype (function (test-state) (values boolean &optional))
                %one-argument %unary-operator %two-arguments
                %three-arguments %eval-paren-expr %term %and-expr %or-expr
                %expr)
         (ftype (function (test-state fixnum) (values boolean &optional))
                %posixtest))

(defun %arg (st idx)
  (declare (type test-state st)
           (type fixnum idx))
  (the cstring (svref (test-state-args st) idx)))

(defun %beyond (st)
  (%syntax-error "missing argument after ~a"
                 (quote-arg (%arg st (1- (test-state-argc st))))))

(defun %advance (st check-p)
  (let ((next (incf (test-state-pos st))))
    (when (and check-p (>= next (test-state-argc st)))
      (%beyond st))
    next))

(defun %unary-advance (st)
  (%advance st t)
  (incf (test-state-pos st)))

(defun %one-argument (st)
  (prog1 (plusp (length (%arg st (test-state-pos st))))
    (incf (test-state-pos st))))

(defun %eval-int-cmp (bop l r)
  ;; Integer operands of test are arbitrary-precision.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ecase bop
    (:eq (= l r))
    (:ge (>= l r))
    (:gt (> l r))
    (:le (<= l r))
    (:lt (< l r))
    (:ne (/= l r))))

(defun %eval-unary-flag (c path buf)
  (declare (type character c)
           (type cstring path)
           (type stat-buf buf))
  (let ((amode (case c (#\r +r-ok+) (#\w +w-ok+) (#\x +x-ok+))))
    (when amode (return-from %eval-unary-flag (%access-ok-p path amode))))
  (let ((ftype (case c
                 (#\f +s-ifreg+) (#\d +s-ifdir+) (#\S +s-ifsock+)
                 (#\c +s-ifchr+) (#\b +s-ifblk+) (#\p +s-ififo+))))
    (when ftype (return-from %eval-unary-flag (%file-type-p path buf ftype))))
  (let ((mbit (case c (#\u +s-isuid+) (#\g +s-isgid+) (#\k +s-isvtx+))))
    (when mbit (return-from %eval-unary-flag (%mode-bit-p path buf mbit))))
  (case c
    (#\e (%call-stat path buf))
    ((#\L #\h) (%file-type-p path buf +s-iflnk+ nil))
    (#\N (%modified-since-read-p path buf))
    (#\O (%same-owner-p path buf))
    (#\G (%same-group-p path buf))
    (#\s (%nonempty-file-p path buf))
    (#\t (let ((fd (%find-int path)))
           (and (<= 0 fd +int-max+) (not (zerop (%isatty fd))))))
    (#\n (plusp (length path)))
    (#\z (zerop (length path)))))

(defun %unary-operator (st)
  (let* ((pos (test-state-pos st))
         (c (char (%arg st pos) 1)))
    (unless (%valid-unary-char-p c)
      (%syntax-error "~a: unary operator expected" (quote-arg (%arg st pos))))
    (%unary-advance st)
    (%eval-unary-flag c (%arg st (1- (test-state-pos st))) (test-state-b1 st))))

(defun %eval-binary-op (st l-is-l bop)
  (when l-is-l (%advance st nil))
  (let* ((pos (test-state-pos st))
         (op (1+ pos))
         (r-is-l (and (< op (- (test-state-argc st) 2))
                      (string= (%arg st (+ pos 2)) "-l"))))
    (when r-is-l (%advance st nil))
    (incf (test-state-pos st) 3)
    (let ((left (%arg st (1- op)))
          (right (%arg st (if r-is-l (+ op 2) (1+ op)))))
      (case bop
        ((:eq :ge :gt :le :lt :ne)
         (%eval-int-cmp bop
                        (if l-is-l (length left) (%find-int left))
                        (if r-is-l (length right) (%find-int right))))
        ((:nt :ot)
         (when (or l-is-l r-is-l)
           (%syntax-error "~a does not accept -l" (%arg st op)))
         (multiple-value-bind (s1 n1) (%get-mtime left (test-state-b1 st))
           (multiple-value-bind (s2 n2) (%get-mtime right (test-state-b2 st))
             (let ((cmp (%timespec-cmp s1 n1 s2 n2)))
               (if (eq bop :ot) (< cmp 0) (> cmp 0))))))
        (:ef
         (when (or l-is-l r-is-l)
           (%syntax-error "-ef does not accept -l"))
         (%same-file-p left right (test-state-b1 st) (test-state-b2 st)))
        ((:eq-str :ne-str)
         (eq (string= left right) (eq bop :eq-str)))
        ((:gt-str :lt-str)
         (let ((cmp (%strcoll left right)))
           (if (eq bop :lt-str) (< cmp 0) (> cmp 0))))))))

(defun %two-arguments (st)
  (let ((tok (%arg st (test-state-pos st))))
    (cond
      ((string= tok "!")
       (%advance st nil)
       (not (%one-argument st)))
      ((= (length tok) 2)
       (if (char= (char tok 0) #\-)
           (%unary-operator st)
           (%beyond st)))
      (t (%beyond st)))))

(defun %three-arguments (st)
  (let* ((pos (test-state-pos st))
         (tok1 (%arg st pos))
         (tok2 (%arg st (1+ pos)))
         (bop (%binop tok2)))
    (cond
      (bop (%eval-binary-op st nil bop))
      ((string= tok1 "!")
       (%advance st t)
       (not (%two-arguments st)))
      ((and (string= tok1 "(") (string= (%arg st (+ pos 2)) ")"))
       (%advance st nil)
       (prog1 (%one-argument st)
         (%advance st nil)))
      ((or (string= tok2 "-a") (string= tok2 "-o")
           (string= tok2 ">") (string= tok2 "<"))
       (%expr st))
      (t
       (%syntax-error "~a: binary operator expected" (quote-arg tok2))))))

(defun %count-paren-args (st)
  (let ((pos (test-state-pos st))
        (argc (test-state-argc st)))
    (loop for nargs of-type fixnum from 1 to 4
          when (or (>= (+ pos nargs) argc)
                   (string= (%arg st (+ pos nargs)) ")"))
            do (return-from %count-paren-args nargs))
    (the fixnum (- argc pos))))

(defun %eval-paren-expr (st)
  (%advance st t)
  (let ((val (%posixtest st (%count-paren-args st)))
        (pos (test-state-pos st)))
    (cond
      ((>= pos (test-state-argc st))
       (%syntax-error "~a expected" (quote-arg ")")))
      ((string/= (%arg st pos) ")")
       (%syntax-error "~a expected, found ~a"
                      (quote-arg ")") (quote-arg (%arg st pos)))))
    (%advance st nil)
    val))

(defun %term (st)
  (let ((negated nil))
    (loop while (and (< (test-state-pos st) (test-state-argc st))
                     (string= (%arg st (test-state-pos st)) "!"))
          do (%advance st t)
             (setf negated (not negated)))
    (let ((pos (test-state-pos st))
          (argc (test-state-argc st)))
      (when (>= pos argc)
        (%beyond st))
      (let* ((tok (%arg st pos))
             (val (cond
                    ((string= tok "(")
                     (%eval-paren-expr st))
                    ((and (<= 4 (- argc pos))
                          (string= tok "-l")
                          (%binop (%arg st (+ pos 2))))
                     (%eval-binary-op st t (%binop (%arg st (+ pos 2)))))
                    ((and (<= 3 (- argc pos))
                          (%binop (%arg st (1+ pos))))
                     (%eval-binary-op st nil (%binop (%arg st (1+ pos)))))
                    ((and (= (length tok) 2)
                          (char= (char tok 0) #\-)
                          (char/= (char tok 1) #\a)
                          (char/= (char tok 1) #\o))
                     (%unary-operator st))
                    (t
                     (prog1 (plusp (length tok))
                       (%advance st nil))))))
        (if negated (not val) val)))))

(defun %and-expr (st)
  (let ((val t))
    (loop
      (unless (%term st)
        (setf val nil))
      (let ((pos (test-state-pos st)))
        (unless (and (< pos (test-state-argc st))
                     (string= (%arg st pos) "-a"))
          (return val)))
      (%advance st nil))))

(defun %or-expr (st)
  (let ((val nil))
    (loop
      (when (%and-expr st)
        (setf val t))
      (let ((pos (test-state-pos st)))
        (unless (and (< pos (test-state-argc st))
                     (string= (%arg st pos) "-o"))
          (return val)))
      (%advance st nil))))

(defun %expr (st)
  (when (>= (test-state-pos st) (test-state-argc st))
    (%beyond st))
  (%or-expr st))

(defun %posixtest (st nargs)
  (case nargs
    (1 (%one-argument st))
    (2 (%two-arguments st))
    (3 (%three-arguments st))
    (4
     (let ((pos (test-state-pos st)))
       (cond
         ((string= (%arg st pos) "!")
          (%advance st t)
          (not (%three-arguments st)))
         ((and (string= (%arg st pos) "(")
               (string= (%arg st (+ pos 3)) ")"))
          (%advance st nil)
          (prog1 (%two-arguments st)
            (%advance st nil)))
         (t (%expr st)))))
    (t (%expr st))))

(defun eval-test-args (args-vec)
  "Evaluate ARGS-VEC (without argv[0] and without trailing ']' in '[' mode).
Returns T (exit 0) or NIL (exit 1); exits 2 on syntax errors."
  (let* ((args (map 'simple-vector #'cstr args-vec))
         (argc (length args)))
    (when (zerop argc)
      (return-from eval-test-args nil))
    (let* ((st (%make-test-state args argc (%stat-buf) (%stat-buf)))
           (res (%posixtest st argc)))
      (when (/= (test-state-pos st) argc)
        (%syntax-error "extra argument ~a"
                       (quote-arg (%arg st (test-state-pos st)))))
      res)))

;;; api.cl ends here
