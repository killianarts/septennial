;;;; Load and run the practice window from this directory:
;;;;
;;;;   sbcl --load run.lisp

(require :asdf)
(let ((ns (probe-file (merge-pathnames "Learning/lisp/cl-nextstep/cl-nextstep.asd"
                                       (user-homedir-pathname)))))
  (when ns
    (asdf:load-asd ns)))
(asdf:load-asd (merge-pathnames "window.asd" *load-truename*))
(asdf:load-system "window")
(window:main)
(uiop:quit 0)
