;;; cli-options.cl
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

;;; Option parsing for stat: -L/--dereference, -f/--file-system, --cached=MODE,
;;; -c/--format, --printf, -t/--terse, --help, --version, POSIXLY_CORRECT
;;; permutation.

;;; Code:

(in-package :stat)

(declaim (optimize (speed 3) (safety 1)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("dereference" nil :dereference)
    ("file-system" nil :file-system)
    ("format" t :format)
    ("printf" t :printf)
    ("terse" nil :terse)
    ("cached" t :cached)
    ("help" nil :help)
    ("version" nil :version)))

(declaim (type list *cached-modes*))
(defparameter *cached-modes*
  '(("default" . :default)
    ("never" . :never)
    ("always" . :always)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... FILE...
Display file or file system status.

Mandatory arguments to long options are mandatory for short options too.
  -L, --dereference
         follow links
  -f, --file-system
         display file system status instead of file status
      --cached=MODE
         specify how to use cached attributes;
         useful on remote file systems. See MODE below
  -c, --format=FORMAT
         use the specified FORMAT instead of the default;
         output a newline after each use of FORMAT
      --printf=FORMAT
         like --format, but interpret backslash escapes,
         and do not output a mandatory trailing newline;
         if you want a newline, include \\n in FORMAT
  -t, --terse
         print the information in terse form
      --help
         display this help and exit
      --version
         output version information and exit

The MODE argument of --cached can be: always, never, or default.
'always' will use cached attributes if available, while
'never' will try to synchronize with the latest attributes, and
'default' will leave it up to the underlying file system.

The valid format sequences for files (without --file-system):

  %a   permission bits in octal (see '#' and '0' printf flags)
  %A   permission bits and file type in human readable form
  %b   number of blocks allocated (see %B)
  %B   the size in bytes of each block reported by %b
  %C   SELinux security context string
  %d   device number in decimal (st_dev)
  %D   device number in hex (st_dev)
  %Hd  major device number in decimal
  %Ld  minor device number in decimal
  %f   raw mode in hex
  %F   file type
  %g   group ID of owner
  %G   group name of owner
  %h   number of hard links
  %i   inode number
  %m   mount point
  %n   file name
  %Qn  quoted file name
  %N   quoted file name with dereference if symbolic link
  %o   optimal I/O transfer size hint
  %s   total size, in bytes
  %r   device type in decimal (st_rdev)
  %R   device type in hex (st_rdev)
  %Hr  major device type in decimal, for character/block device special files
  %Lr  minor device type in decimal, for character/block device special files
  %t   major device type in hex, for character/block device special files
  %T   minor device type in hex, for character/block device special files
  %u   user ID of owner
  %U   user name of owner
  %w   time of file birth, human-readable; - if unknown
  %W   time of file birth, seconds since Epoch; 0 if unknown
  %x   time of last access, human-readable
  %X   time of last access, seconds since Epoch
  %y   time of last data modification, human-readable
  %Y   time of last data modification, seconds since Epoch
  %z   time of last status change, human-readable
  %Z   time of last status change, seconds since Epoch

Valid format sequences for file systems:

  %a   free blocks available to non-superuser
  %b   total data blocks in file system
  %c   total file nodes in file system
  %d   free file nodes in file system
  %f   free blocks in file system
  %i   file system ID in hex
  %l   maximum length of filenames
  %n   file name
  %Qn  quoted file name
  %s   block size (for faster transfers)
  %S   fundamental block size (for block counts)
  %t   file system type in hex
  %T   file system type in human readable form

--terse is equivalent to the following FORMAT:
    %Qn %s %b %f %u %g %D %i %h %t %T %X %Y %Z %W %o
--terse --file-system is equivalent to the following FORMAT:
    %Qn %i %l %t %s %S %b %f %a %c %d

Your shell may have its own version of stat, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.
~%~?" *invocation-name* *help-header* '("stat")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "stat (CL consutils) ~a~%~a
Original coreutils version written by Michael Meskes.
" *version* *copyright-header*))

(defun operand-failure (control &rest args)
  (apply #'diag control args)
  (format *error-output* "Try '~a --help' for more information.~%"
          *invocation-name*)
  (finish-output *error-output*)
  (sb-ext:exit :code +exit-failure+ :abort t))
(defun %matching-cached-modes (str)
  "Return the entries of *CACHED-MODES* that STR can stand for."
  (declare (type cstring str))
  (let ((exact (find-if (lambda (e) (string= str (the cstring (car e))))
                        *cached-modes*)))
    (if exact
        (list exact)
        (remove-if-not
         (lambda (e)
           (let ((name (the cstring (car e))))
             (and (<= (length str) (length name))
                  (string= str name :end2 (length str)))))
         *cached-modes*))))

(defun %cached-mode-failure (kind str)
  "Exit, saying that STR is a KIND argument for --cached."
  (operand-failure "~a argument ~a for '--cached'~%~
                    Valid arguments are:~{~%  - '~a'~}"
                   kind (quote-arg str) (mapcar #'car *cached-modes*)))

(defun %parse-cached-mode (str)
  "Return the caching mode that the --cached argument STR names."
  (with-cstrings (str)
    (let ((cands (%matching-cached-modes str)))
      (cond ((or (null cands) (zerop (length str)))
             (%cached-mode-failure "invalid" str))
            ((cdr cands) (%cached-mode-failure "ambiguous" str))
            (t (cdr (first cands)))))))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a STAT-CONFIG. Exits 1 on invalid usage."
  (let ((config (make-stat-config)))
    (setf (stat-config-files config)
          (with-cli-args (args :long *long-options*
                               :short "Lftc:"
                               :prefix *invocation-name*
                               :exit-code +exit-failure+
                               :value value)
            ((#\L :dereference)
             (setf (stat-config-follow-links-p config) t))
            ((#\f :file-system)
             (setf (stat-config-file-system-p config) t))
            ((#\t :terse)
             (setf (stat-config-terse-p config) t))
            ((#\c :format)
             (setf (stat-config-format-str config) value
                   (stat-config-interpret-escapes-p config) nil
                   (stat-config-trailing-delim config) (string #\Newline)))
            (:printf
             (setf (stat-config-format-str config) value
                   (stat-config-interpret-escapes-p config) t
                   (stat-config-trailing-delim config) ""))
            (:cached
             (setf (stat-config-cached-mode config)
                   (%parse-cached-mode value)))
            (:help
             (setf (stat-config-action config) :help)
             (return-from parse-cli-args config))
            (:version
             (setf (stat-config-action config) :version)
             (return-from parse-cli-args config))))
    (when (null (stat-config-files config))
      (operand-failure "missing operand"))
    config))

;;; cli-options.cl ends here
