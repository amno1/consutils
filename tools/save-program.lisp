;;;; save-program.lisp -- load compiled files and save them as an executable.

;;; build-program.lisp runs this in a Lisp that has never loaded ASDF.

(defun run-program-entry (function)
  "Run FUNCTION as the program and exit.
A serious condition that nothing handles exits with status 99, which is what
an executable made by asdf:make does."
  (handler-bind
      ((serious-condition
         (lambda (condition)
           (ignore-errors
            (format *error-output* "~&Fatal condition:~%~a~%" condition)
            (sb-debug:print-backtrace :stream *error-output*)
            (finish-output *error-output*))
           (sb-ext:exit :code 99))))
    (sb-ext:exit :code (if (funcall function) 0 1))))

(defun load-step (step)
  "Load one STEP: a keyword naming an SBCL module, or a compiled file."
  (if (keywordp step)
      (require step)
      (load step)))

(defun save-program (plan)
  "Load the steps in PLAN and save the executable it describes.
PLAN is a list of the output file, the name of the function to call, and the
steps that load the program."
  (destructuring-bind (output entry steps) plan
    (mapc #'load-step steps)
    (let ((function (fdefinition (read-from-string entry))))
      (sb-ext:save-lisp-and-die
       output
       :executable t
       :save-runtime-options t
       :toplevel (lambda () (run-program-entry function))))))
