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

(declaim (inline clamp-ulong))

(defun clamp-ulong (n)
  "Return N brought into the range of an unsigned long."
  (declare (type integer n))
  ;; The integer is of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((minusp n) 0)
        ((typep n '(unsigned-byte 64)) n)
        (t +ulong-max+)))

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
               (i (or (position-if-not
                       (lambda (c) (whitespace-char-p c :ascii))
                       string)
                      n)))
          (declare (type fixnum n i))
          (if (and (< i n) (decimal-digit-char-p (char string i) :ascii))
              (let*
                  ((end (or (position-if-not
                             (lambda (c) (decimal-digit-char-p c :ascii))
                             string :start i)
                            n))
                   (value
                    (clamp-ulong (parse-integer string :start i :end end)))
                   (rest (or (position-if-not
                              (lambda (c) (whitespace-char-p c :ascii))
                              string :start end)
                             n)))
                (declare (type fixnum end rest))
                (cond ((= rest n) value)
                      ((char= (char string rest) #\,) value)
                      (t 0)))
              0)))))

(defun %mask-count (mask size)
  "Ask for the affinity mask in the SIZE bytes at MASK.

Returns the number of CPUs in it, or NIL and the errno."
  (declare (type sb-sys:system-area-pointer mask)
           (type (integer 8 1048576) size))
  ;; The count and errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (dotimes (i (floor size 8))
    (setf (sb-sys:sap-ref-64 mask (* 8 i)) 0))
  (if (zerop (%sched-getaffinity 0 size mask))
      (values (loop for i of-type fixnum below (floor size 8)
                    sum (logcount (sb-sys:sap-ref-64 mask (* 8 i)))
                      of-type fixnum)
              nil)
      (values nil (errno))))

(defun %large-affinity-count ()
  "AFFINITY-COUNT where the mask takes more than 128 bytes."
  ;; The mask is passed as a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for size of-type (integer 256 2097152) = 256 then (* 2 size)
        while (<= size 1048576)
        do (let ((mask (make-array (floor size 8)
                                   :element-type '(unsigned-byte 64))))
             (multiple-value-bind (count err)
                 (sb-sys:with-pinned-objects (mask)
                   (%mask-count (sb-sys:vector-sap mask) size))
               (when count (return count))
               (unless (eql err sb-posix:einval) (return 0))))
        finally (return 0)))

(declaim (ftype (function () (values (integer 0 8388608) &optional))
                affinity-count))

(defun affinity-count ()
  "The number of CPUs in the affinity mask of the process, or 0."
  ;; The mask is passed as a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((mask (array (sb-alien:unsigned 64) 16)))
    (multiple-value-bind (count err)
        (%mask-count (sb-alien:alien-sap mask) 128)
      (cond (count count)
            ((eql err sb-posix:einval) (%large-affinity-count))
            (t 0)))))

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
  ;; The lines are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (values
    (if (probe-file "/sys/fs/cgroup/cgroup.controllers")
        "/sys/fs/cgroup"
        (ignore-errors
         (with-open-file (in "/proc/self/mounts" :external-format :latin-1)
           (loop for line = (read-line in nil nil)
                 while line
                 when (search " cgroup2 " line)
                   do (multiple-value-bind (device directory type)
                          (parse-mount-line line)
                        (declare (ignore device))
                        (when (equal type "cgroup2")
                          (return (cstr directory))))))))))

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

(defun %parse-quota (line)
  "Return the quota and the period that LINE of cpu.max gives, or NIL."
  (declare (type string line))
  ;; The numbers are of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((blank-p (c) (char= c #\Space)))
    (let* ((q-start (position-if-not #'blank-p line))
           (q-end (and q-start (position-if #'blank-p line :start q-start)))
           (p-start (and q-end
                         (position-if-not #'blank-p line :start q-end)))
           (p-end (and p-start
                       (or (position-if #'blank-p line :start p-start)
                           (length line)))))
      (when p-end
        (flet ((number-between (start end)
                 (multiple-value-bind (n stop)
                     (parse-integer line :start start :end end
                                         :junk-allowed t)
                   (and n (= stop end) (typep n '(signed-byte 64)) n))))
          (values (number-between q-start q-end)
                  (number-between p-start p-end)))))))

(defun %quota-at (directory)
  "Return the CPUs, as a ratio, that the cpu.max of DIRECTORY allows, or NIL."
  (declare (type string directory))
  ;; The ratio is of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((line (%read-file-line (concatenate 'string directory "/cpu.max"))))
    ;; "max" does not parse as a number.
    (when line
      (multiple-value-bind (quota period) (%parse-quota line)
        (and quota period (plusp period) (>= quota 0)
             (/ quota period))))))

(defun %parent-cgroup (cgroup)
  "Return the cgroup above CGROUP, or NIL if it is the top one."
  (declare (type string cgroup))
  ;; The positions are of a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((slash (position #\/ cgroup :from-end t)))
    (cond ((null slash) nil)
          ((and (zerop slash) (> (length cgroup) 1)) "/")
          (t (let ((parent (subseq cgroup 0 slash)))
               (and (plusp (length parent)) parent))))))

(defun cgroup-cpu-quota ()
  "The lowest CPU quota (as a number of CPUs, at least 1) along the cgroup
v2 hierarchy of this process, or NIL if there is none."
  ;; The quotas are ratios of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((cgroup (%own-cgroup))
         (mount (and cgroup (%cgroup2-mount)))
         (quota nil))
    (when mount
      (loop for group = cgroup then (%parent-cgroup group)
            while group
            do (let ((cpus (%quota-at (concatenate 'string mount group))))
                 (when (and cpus (or (null quota) (< cpus quota)))
                   (setf quota (max 1 (min most-positive-fixnum
                                           (floor (+ cpus 1/2)))))))
            until (eql quota 1)))
    quota))

(defun %cpu-quota ()
  "The CPU quota, if the scheduler of this process honours it."
  (case (%sched-getscheduler 0)
    ((-1 1 2 6) nil) ; error, FIFO, RR, DEADLINE
    (t (cgroup-cpu-quota))))

(declaim (ftype (function (t) (values (integer 1 8388608) &optional))
                %available))

(defun %available (query)
  (ecase query
    (:current
     (let ((n (affinity-count)))
       (if (> n 0)
           n
           (online-processors))))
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
    (declare (type (unsigned-byte 64) limit))
    ;; An unsigned long is not always a fixnum.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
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
