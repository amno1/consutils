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

;;; num_processors of gnulib: how many processing units are available.
;;;
;;;   :all                  the installed processors (sysconf CONF)
;;;   :current              the CPUs in this process's affinity mask, at most
;;;                         the cgroup v2 CPU quota
;;;   :current-overridable  as :current, but OMP_NUM_THREADS sets the count
;;;                         and OMP_THREAD_LIMIT caps it

;;; Code:

(in-package :nproc.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +ulong-max+ (1- (expt 2 64)))

(defun %space-p (c)
  (case c ((#\Space #\Tab #\Newline #\Return #\Page #\Vt) t)))

(declaim (inline clamp-ulong))

(defun clamp-ulong (n)
  (declare (type integer n))
  (if (typep n '(unsigned-byte 64)) n +ulong-max+))

(declaim
 (ftype (function ((or null string)) (values (unsigned-byte 64) &optional))
        parse-omp-threads))
(defun parse-omp-threads (string)
  "parse_omp_threads: a positive decimal number, with optional white
   space around it, or the first number of a comma separated list; 0 if
   STRING is NIL or anything else."
  ;; The result can be any unsigned long, so it is boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (null string)
      0
      (with-cstrings (string)
        (let* ((n (length string))
               (i (or (position-if-not #'%space-p string) n)))
          (declare (type fixnum n i))
          (if (and (< i n) (digit-char-p (char string i)))
              (let*
                  ((end (or (position-if-not #'digit-char-p string :start i) n))
                   (value
                    (clamp-ulong (parse-integer string :start i :end end)))
                   (rest (or (position-if-not #'%space-p string :start end) n)))
                (declare (type fixnum end rest))
                (cond ((= rest n) value)
                      ((char= (char string rest) #\,) value)
                      (t 0)))
              0)))))

(defun affinity-count ()
  "The number of CPUs in the affinity mask of the process, or 0."
  (loop for size of-type (integer 1 4194304) = 128 then (* 2 size)
        while (<= size (* 1024 1024))
        for mask = (make-array size :element-type '(unsigned-byte 8)
                               :initial-element 0)
        for rc = (sb-sys:with-pinned-objects (mask)
                   (%sched-getaffinity 0 size (sb-sys:vector-sap mask)))
        do (cond ((zerop rc)
                  (return (loop for b of-type (unsigned-byte 8) across mask
                                sum (logcount b) of-type fixnum)))
                 ((/= (errno) sb-posix:einval)
                  (return 0)))
        finally (return 0)))

(declaim (ftype (function (string) (values (or null cstring) &optional))
                %read-file-line))
(defun %read-file-line (path)
  (values
    (ignore-errors
     (with-open-file (in path :external-format :latin-1)
       (let ((line (read-line in nil nil)))
         (and line (cstr line)))))))

(declaim
 (ftype (function () (values (or null cstring) &optional)) %cgroup2-mount))
(defun %cgroup2-mount ()
  (values
    (if (probe-file "/sys/fs/cgroup/cgroup.controllers")
        "/sys/fs/cgroup"
        (ignore-errors
         (with-open-file (in "/proc/self/mounts" :external-format :latin-1)
           (loop for line = (read-line in nil nil)
                 while line
                 do (let* ((fields (split-fields line)))
                      (declare (type list fields))
                      (when
                          (and (>= (length fields) 3)
                               (string= (the cstring (third fields)) "cgroup2"))
                        (return (second fields))))))))))

(declaim (ftype (function (string) (values list &optional)) split-fields))
(defun split-fields (line)
  (with-cstrings (line)
    (loop with start = 0
          for end = (position #\Space line :start start)
          collect (subseq line start end)
          while end
          do (setf start (1+ end)))))

(declaim (ftype (function () (values (or null cstring) &optional)) %own-cgroup))
(defun %own-cgroup ()
  "The cgroup v2 path of this process (from /proc/self/cgroup), or NIL."
  (values
    (ignore-errors
     (with-open-file (in "/proc/self/cgroup" :external-format :latin-1)
       (loop for line = (read-line in nil nil)
             while line
             do (let ((line (cstr line)))
                  (when (and (>= (length line) 4) (string= "0::/" line :end2 4))
                    (return (subseq line 3)))))))))

(declaim
 (ftype
  (function () (values (or null (integer 1 #.most-positive-fixnum)) &optional))
  cgroup-cpu-quota))
(defun cgroup-cpu-quota ()
  "The lowest CPU quota (as a number of CPUs, at least 1) along the cgroup
   v2 hierarchy of this process, or NIL if there is none."
  (let ((cgroup (%own-cgroup))
        (mount (and (%own-cgroup) (%cgroup2-mount)))
        (quota nil))
    (declare (type (or null cstring) cgroup mount)
             (type (or null (integer 1 #.most-positive-fixnum)) quota))
    (when (and cgroup mount)
      (loop while (plusp (length cgroup))
            do (let ((line (%read-file-line
                            (format nil "~a~a/cpu.max" mount cgroup))))
                 (when (and line (not (and (>= (length line) 3)
                                           (string= "max" line :end2 3))))
                   (let*
                       ((fields (remove "" (split-fields line) :test #'string=))
                        (f1 (first fields))
                        (f2 (second fields)))
                     (declare (type list fields))
                     (when (and f1 f2)
                       (multiple-value-bind (q qend)
                           (parse-integer (the cstring f1) :junk-allowed t)
                         (multiple-value-bind (p pend)
                             (parse-integer (the cstring f2) :junk-allowed t)
                           (declare (type fixnum qend pend))
                           (when (and q p
                                      (= qend (length (the cstring f1)))
                                      (= pend (length (the cstring f2)))
                                      (typep q 'fixnum)
                                      (typep p 'fixnum)
                                      (plusp p)
                                      (>= q 0))
                             (let ((ncpus (/ (float q 1d0) (float p 1d0))))
                               (declare (type (double-float 0d0 1d18) ncpus))
                               (when
                                   (or (null quota) (< ncpus (float quota 1d0)))
                                 (setf quota
                                       (max 1 (the (integer
                                                    0 #.most-positive-fixnum)
                                                   (floor (+ ncpus 0.5d0)))))
                                 (when (= quota 1) (setf cgroup "")))))))))))
               (let ((slash (position #\/ cgroup :from-end t)))
                 (cond ((null slash) (return))
                       ((and (zerop slash) (> (length cgroup) 1))
                        (setf cgroup "/"))
                       (t (setf cgroup (subseq cgroup 0 slash)))))))
    quota))

(defun %cpu-quota ()
  "The CPU quota, if the scheduler of this process honours it."
  (case (%sched-getscheduler 0)
    ((-1 1 2 6) nil)                    ; error, FIFO, RR, DEADLINE
    (t (cgroup-cpu-quota))))

(defun %available (query)
  (ecase query
    (:current
     (let ((n (affinity-count)))
       (if (> n 0)
           n
           (let ((n (the fixnum (%sysconf +sc-nprocessors-onln+))))
             (if (> n 0) n 1)))))
    (:all
     (let ((n (the fixnum (%sysconf +sc-nprocessors-conf+))))
       (when (or (= n 1) (= n 2))
         (setf n (max n (affinity-count))))
       (if (> n 0) n 1)))))

(declaim (ftype (function (keyword &key (:environment function))
                          (values (unsigned-byte 64) &optional))
                num-processors))
(defun num-processors (query &key (environment #'sb-ext:posix-getenv))
  "QUERY is :ALL, :CURRENT or :CURRENT-OVERRIDABLE."
  (let ((limit +ulong-max+))
    (when (eq query :current-overridable)
      (let ((threads
             (parse-omp-threads (funcall environment "OMP_NUM_THREADS")))
            (cap (parse-omp-threads (funcall environment "OMP_THREAD_LIMIT"))))
        (when (zerop cap) (setf cap +ulong-max+))
        (when (plusp threads)
          (return-from num-processors (min threads cap)))
        (setf limit cap query :current)))
    (when (and (eq query :current) (> limit 1))
      (let ((quota (%cpu-quota)))
        (when quota (setf limit (min quota limit)))))
    (if (> limit 1)
        (min (%available query) limit)
        limit)))
;;; api.cl ends here
