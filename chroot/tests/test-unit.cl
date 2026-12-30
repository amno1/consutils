;;; test-unit.cl — Unit and regression tests for :chroot / :chroot/api.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)
  (require :sb-posix))

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(let* ((test-dir (make-pathname :directory (pathname-directory *load-truename*)))
       (chroot-dir (truename (merge-pathnames "../" test-dir))))
  (pushnew chroot-dir asdf:*central-registry* :test #'equal)
  (let ((asd (merge-pathnames "chroot.asd" chroot-dir)))
    (asdf:load-asd asd))
  (let ((common-asd (merge-pathnames "../../conslib/conslib.asd" chroot-dir))
        (cc-asd (merge-pathnames "../../character-classes/character-classes.asd" chroot-dir)))
    (when (probe-file common-asd) (asdf:load-asd common-asd))
    (when (probe-file cc-asd) (asdf:load-asd cc-asd)))
  (asdf:load-system "chroot/cli"))

(defpackage #:consutils.tests.chroot-unit
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.chroot-unit)

(defun capture-fd2 (thunk)
  "Invoke THUNK while capturing bytes written to POSIX file descriptor 2."
  (multiple-value-bind (rfd wfd) (sb-posix:pipe)
    (let ((saved-fd2 (sb-posix:dup 2)))
      (unwind-protect
           (progn
             (sb-posix:dup2 wfd 2)
             (sb-posix:close wfd)
             (setf wfd nil)
             (let ((vals (multiple-value-list (funcall thunk))))
               (sb-posix:dup2 saved-fd2 2)
               (let ((buf (make-array 512 :element-type '(unsigned-byte 8)))
                     (out (make-array 0 :element-type '(unsigned-byte 8)
                                        :adjustable t :fill-pointer 0)))
                 (loop
                   (let ((n (sb-posix:read rfd (sb-sys:vector-sap buf) (length buf))))
                     (when (zerop n) (return))
                     (dotimes (i n)
                       (vector-push-extend (aref buf i) out))))
                 (values (bytes->latin1 out) vals))))
        (ignore-errors (sb-posix:dup2 saved-fd2 2))
        (ignore-errors (sb-posix:close saved-fd2))
        (when wfd (ignore-errors (sb-posix:close wfd)))
        (ignore-errors (sb-posix:close rfd))))))

(defun trigger-enoent ()
  (handler-case (sb-posix:stat "/nonexistent_chroot_enoent_probe_xyz")
    (error () nil)))

;;; 1. %parse-id-number boundaries & overflow
(check-eq "parse-id 0" '(0 0)
          (multiple-value-list (chroot.api::%parse-id-number "0")))
(check-eq "parse-id u32 max-1" '(4294967294 0)
          (multiple-value-list (chroot.api::%parse-id-number "4294967294")))
(check-eq "parse-id u32 max rejected" '(nil 0)
          (multiple-value-list (chroot.api::%parse-id-number "4294967295")))
(check-eq "parse-id overflow rejected" '(nil 0)
          (multiple-value-list (chroot.api::%parse-id-number "42949672940")))
(check-eq "parse-id +0" '(0 0)
          (multiple-value-list (chroot.api::%parse-id-number "+0")))
(check-eq "parse-id leading ws" '(123 2)
          (multiple-value-list (chroot.api::%parse-id-number "  123")))
(check-eq "parse-id empty" '(nil 0)
          (multiple-value-list (chroot.api::%parse-id-number "")))
(check-eq "parse-id plus only" '(nil 0)
          (multiple-value-list (chroot.api::%parse-id-number "+")))
(check-eq "parse-id -1 rejected" '(nil 0)
          (multiple-value-list (chroot.api::%parse-id-number "-1")))

;;; 2. parse-user-spec
(check-eq "parse-user-spec nonexistent with colon"
          '(nil nil "invalid user" nil)
          (multiple-value-list (chroot.api:parse-user-spec "nosuchuser_xyz:")))
(check-eq "parse-user-spec numeric unknown with colon"
          '(nil nil "invalid spec" nil)
          (multiple-value-list (chroot.api:parse-user-spec "9999999:")))
(check-eq "parse-user-spec legacy dot"
          '(0 0 "warning: '.' should be ':'" t)
          (multiple-value-list (chroot.api:parse-user-spec "0.0")))

;;; 3. %lookup-group-token & parse-additional-groups (\f/\v whitespace, commas)
(check-eq "group token formfeed numeric" '(0 nil)
          (multiple-value-list
           (chroot.api::%lookup-group-token (format nil "~c0" #\Page))))
(check-eq "group token vtab +numeric" '(0 nil)
          (multiple-value-list
           (chroot.api::%lookup-group-token (format nil "~c+0" (code-char 11)))))
(check-eq "additional groups ,0," '((0) t)
          (multiple-value-list
           (chroot.api:parse-additional-groups ",0,")))
(check-eq "additional groups ,," '(nil nil)
          (multiple-value-list
           (chroot.api:parse-additional-groups ",,")))

;;; 4. No stale errno in diagnostics
(let ((conslib.common:*program-name* "chroot"))
  (multiple-value-bind (errtext vals)
      (capture-fd2
       (lambda ()
         (trigger-enoent)
         (chroot.api:parse-additional-groups "nosuchgroup_xyz" :show-errors t)))
    (check-eq "bad group return" '(nil nil) vals)
    (check-cond "bad group no stale errno"
                (string= errtext "chroot: invalid group 'nosuchgroup_xyz'
")))
  (multiple-value-bind (errtext vals)
      (capture-fd2
       (lambda ()
         (trigger-enoent)
         (let ((ids (chroot.driver::make-ids :uid 9999999)))
           (chroot.driver::%complete-from-passwd ids nil))))
    (check-eq "unknown uid return" '(nil) vals)
    (check-cond "unknown uid no stale errno"
                (string= errtext "chroot: no group specified for unknown uid: 9999999
"))))

;;; 5. user-groups returns (VALUES GIDS NIL) cleanly
(multiple-value-bind (gids err) (conslib.common:user-groups "root" 0)
  (check-cond "user-groups root returns list" (and (listp gids) (member 0 gids)))
  (check-eq "user-groups root nil err" nil err))

;;; 6. %lookup-outside & %parse-spec-inside state preservation / reset
(let ((ids (chroot.driver::make-ids)))
  (chroot.driver::%lookup-outside ids "0.0" nil)
  (check-eq "lookup-outside legacy dot uid" 0 (chroot.driver::ids-uid ids))
  (check-eq "lookup-outside legacy dot gid" 0 (chroot.driver::ids-gid ids))
  (check-eq "lookup-outside legacy dot inferred" nil (chroot.driver::ids-gid-inferred ids)))

(let ((ids (chroot.driver::make-ids :uid 0 :gid 0 :gid-inferred t
                             :username "root" :outer-gids '(0) :outer-gids-p t)))
  (capture-fd2 (lambda () (chroot.driver::%parse-spec-inside ids "0" nil)))
  (check-eq "same numeric uid preserves inferred gid" 0 (chroot.driver::ids-gid ids))
  (check-eq "same numeric uid preserves inferred flag" t (chroot.driver::ids-gid-inferred ids))
  (check-eq "same numeric uid preserves outer-gids-p" t (chroot.driver::ids-outer-gids-p ids)))

(let ((ids (chroot.driver::make-ids :uid 1000 :gid 1000 :gid-inferred t
                             :username "alice" :outer-gids '(1000) :outer-gids-p t)))
  (capture-fd2 (lambda () (chroot.driver::%parse-spec-inside ids "2000" nil)))
  (check-eq "changed uid updates uid" 2000 (chroot.driver::ids-uid ids))
  (check-eq "changed uid clears inferred gid" nil (chroot.driver::ids-gid ids))
  (check-eq "changed uid clears inferred flag" nil (chroot.driver::ids-gid-inferred ids))
  (check-eq "changed uid clears username" nil (chroot.driver::ids-username ids))
  (check-eq "changed uid clears outer-gids" nil (chroot.driver::ids-outer-gids ids))
  (check-eq "changed uid clears outer-gids-p" nil (chroot.driver::ids-outer-gids-p ids)))

(let ((ids (chroot.driver::make-ids :uid 1000 :gid 1000 :gid-inferred t
                             :username "alice" :outer-gids '(10 20) :outer-gids-p t)))
  (capture-fd2 (lambda () (chroot.driver::%parse-spec-inside ids "2000" "wheel,staff")))
  (check-eq "changed uid with explicit --groups preserves outer-gids"
            '(10 20) (chroot.driver::ids-outer-gids ids))
  (check-eq "changed uid with explicit --groups preserves outer-gids-p"
            t (chroot.driver::ids-outer-gids-p ids)))

;;; 7. find-chroot-program guards against directories, non-executables, and bare argv0
(defun call-with-runtime-paths (build-dir runtime-pathname posix-argv thunk)
  (let ((chroot.api::*build-bin-dir* build-dir)
        (saved-runtime sb-ext:*runtime-pathname*)
        (saved-argv sb-ext:*posix-argv*))
    (unwind-protect
         (progn
           (setf sb-ext:*runtime-pathname* runtime-pathname
                 sb-ext:*posix-argv* posix-argv)
           (funcall thunk))
      (setf sb-ext:*runtime-pathname* saved-runtime
            sb-ext:*posix-argv* saved-argv))))

(call-with-runtime-paths nil nil '("chroot")
  (lambda ()
    (check-eq "find-chroot-program bare argv0 fallback"
              "chroot"
              (chroot.api:find-chroot-program))))

(with-temp-dir (dir "find-chroot-")
  (let* ((sub-chroot (path-join dir "chroot"))
         (multi-dir (path-join dir "multi"))
         (multi-chroot (path-join multi-dir "chroot")))
    (sb-posix:mkdir sub-chroot #o755)
    (sb-posix:mkdir multi-dir #o755)
    (touch-file multi-chroot #o755)
    (call-with-runtime-paths dir nil '("chroot")
      (lambda ()
        (check-eq "find-chroot-program skips dir and finds executable"
                  multi-chroot
                  (chroot.api:find-chroot-program)))))
  (let* ((nonexec (path-join dir "chroot")))
    (sb-posix:rmdir nonexec)
    (sb-posix:unlink (path-join (path-join dir "multi") "chroot"))
    (sb-posix:rmdir (path-join dir "multi"))
    (touch-file nonexec #o644)
    (call-with-runtime-paths dir nil '("chroot")
      (lambda ()
        (check-eq "find-chroot-program skips non-executable file"
                  "chroot"
                  (chroot.api:find-chroot-program))))))

;;; 8. spawn-chroot signaled child, wait=nil, and enoent
(with-temp-dir (dir "spawn-chroot-")
  (let ((wrapper (path-join dir "fake-chroot.sh"))
        (conslib.common:*program-name* "chroot"))
    (write-bytes-file wrapper
                      (latin1->bytes (format nil "#!/bin/sh~%shift 2~%exec \"$@\"~%")))
    (sb-posix:chmod wrapper #o755)
    (multiple-value-bind (errtext vals)
        (capture-fd2
         (lambda ()
           (chroot.api:spawn-chroot "/" :program-path wrapper
                                        :command '("/bin/sh" "-c" "kill -TERM $$")
                                        :wait t)))
      (check-eq "spawn-chroot signaled SIGTERM status" '(143 nil 0) vals)
      (check-eq "spawn-chroot signaled no diagnostic" "" errtext))
    (multiple-value-bind (pid stage err)
        (chroot.api:spawn-chroot "/" :program-path wrapper
                                     :command '("/bin/true")
                                     :wait nil)
      (check-cond "spawn-chroot wait=nil returns pid" (and (integerp pid) (plusp pid)))
      (check-eq "spawn-chroot wait=nil stage" nil stage)
      (check-eq "spawn-chroot wait=nil err" 0 err)
      (when (integerp pid)
        (sb-posix:waitpid pid 0)))
    (multiple-value-bind (errtext vals)
        (capture-fd2
         (lambda ()
           (chroot.api:spawn-chroot "/" :program-path "/nonexistent_chroot_prog_xyz"
                                        :wait t)))
      (check-eq "spawn-chroot enoent return"
                (list nil conslib.common:+exit-enoent+ sb-posix:enoent)
                vals)
      (check-cond "spawn-chroot enoent diag"
                  (starts-with-p errtext "chroot: cannot run '/nonexistent_chroot_prog_xyz': ")))))

(report-and-exit)
