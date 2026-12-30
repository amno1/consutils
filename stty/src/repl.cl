;;; repl.cl -- stty as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:stty.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %stty-check (errno device)
  "Signal an error about DEVICE if ERRNO is one."
  ;; Public Lisp API: the device is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when errno
    (error "stty: ~a: ~a" device (conslib.common:strerror errno))))

(defun %stty-change (fd mode settings device)
  "Apply SETTINGS to the terminal on FD, whose settings are MODE."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((need-set (stty.api:apply-settings nil device settings mode)))
    (stty.api:out-flush)
    (when need-set
      (%stty-check (stty.api:write-termios fd stty.api:*tcsetattr-options*
                                           mode)
                   device)
      (let ((taken (stty.api:make-termios-buf)))
        (%stty-check (stty.api:read-termios fd taken) device)
        (unless (stty.api:eq-mode mode taken)
          (error "stty: ~a: unable to perform all requested operations"
                 device))))))

(defun stty:stty (&key all save file settings (stream *standard-output*))
  "Display or change terminal line settings on standard input (or FILE).
SETTINGS is a list of stty setting strings (e.g. '(\"sane\") or '(\"-echo\")).
Returns T."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((stty.api:*program-name* "stty")
        (stty.api:*exit-on-error* nil)
        (stty.api:*out-stream* stream)
        (stty.api:*tcsetattr-options* stty.api:+tcsadrain+)
        (stty.api:*device-fd* 0)
        (device (or file "standard input"))
        (svec
         (coerce (mapcar #'princ-to-string
                         (conslib.lisp:ensure-list settings))
                 'vector))
        (opened-fd -1))
    (when (and (plusp (length svec)) (not all) (not save))
      (stty.api:apply-settings t device svec (stty.api:make-termios-buf)))
    (unwind-protect
         (progn
           (when file
             (setf opened-fd (sb-posix:open file (logior sb-posix:o-rdonly
                                                         sb-posix:o-nonblock))
                   stty.api:*device-fd* opened-fd))
           (let ((fd stty.api:*device-fd*)
                 (mode (stty.api:make-termios-buf)))
             (%stty-check (stty.api:read-termios fd mode) device)
             (cond
               ((or all save (zerop (length svec)))
                (stty.api:display-settings
                 (cond (save :recoverable) (all :all) (t :changed))
                 mode device)
                (stty.api:out-flush))
               (t (%stty-change fd mode svec device)))))
      (when (>= opened-fd 0)
        (ignore-errors (sb-posix:close opened-fd))))
    t))

(defun stty:stty-string (&rest options)
  "Return what STTY writes, as a string.

OPTIONS are the keyword arguments of STTY other than STREAM."
  (with-output-to-string (out)
    (apply #'stty:stty :stream out options)))

;;; repl.cl ends here
