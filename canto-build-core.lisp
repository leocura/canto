;;;; canto-build-core.lisp — Build precompiled executable SBCL core for CANTO
;;;; Usage: sbcl --script canto-build-core.lisp <output-core-path>

#-sbcl
(error "canto-build-core.lisp requires SBCL.")

(defvar cl-user::*canto-no-main* t)
(defvar cl-user::*canto-core-out* (second sb-ext:*posix-argv*))

(unless cl-user::*canto-core-out*
  (format *error-output* "Usage: sbcl --script canto-build-core.lisp <output-core-path>~%")
  (sb-ext:exit :code 2))

(let ((base (or *load-truename* *default-pathname-defaults*))
      (cl-user::*canto-no-main* t))
  (load (merge-pathnames "canto-c-frontend.lisp" base) :verbose nil :print nil)
  (load (merge-pathnames "canto-synth.lisp" base) :verbose nil :print nil))

(setf cl-user::*canto-no-main* nil)

(defun cl-user::canto-core-dispatch ()
  (sb-ext:disable-debugger)
  (let* ((argv sb-ext:*posix-argv*)
         (prog (first argv))
         (entry (second argv))
         (rest-args (cddr argv)))
    (setf sb-ext:*posix-argv* (cons prog rest-args))
    (cond
      ((string= entry "stage1")     (canto.stage1::main))
      ((string= entry "stage4")     (canto.stage4::main))
      ((string= entry "stage5")     (canto.stage5::main))
      ((string= entry "synth")      (canto.synth::main))
      ((string= entry "mini")       (canto.mini:main))
      ((string= entry "c-frontend") (canto.cfrontend:main))
      (t
       (format *error-output* "canto-core: unknown entry '~A'~%" entry)
       (sb-ext:exit :code 2)))
    (sb-ext:exit :code 0)))

(sb-ext:save-lisp-and-die cl-user::*canto-core-out*
                          :toplevel #'cl-user::canto-core-dispatch
                          :executable t
                          :save-runtime-options t)
