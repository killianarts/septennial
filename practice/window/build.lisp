;;;; Dump Window.app.  From this directory:
;;;;
;;;;   sbcl --dynamic-space-size 4096 --disable-debugger --load build.lisp

(require :asdf)

;;; To make a MacOS .app, there are three steps:
;;; 
;;; 1. Create the .app directory and necessary subdirectories.
;;; 
;;; 2. Populate the directories with the necessary files.
;;; 
;;; 3. Create the Lisp executable and put it in the currect subdirectory of the
;;; .app file.

;;; 1. Create the .app directory and necessary subdirectories.
(defparameter *here*
  (uiop:pathname-directory-pathname *load-truename*))

(defun cl-nextstep-asd ()
  (probe-file (merge-pathnames "Learning/lisp/cl-nextstep/cl-nextstep.asd"
                               (user-homedir-pathname))))

(let ((ns (cl-nextstep-asd)))
  (when ns
    (asdf:load-asd ns)))
(asdf:load-asd (merge-pathnames "window.asd" *here*))
(asdf:load-system "window")

(defparameter *app*
  (merge-pathnames "Window.app/" *here*))
(defparameter *macos*
  (merge-pathnames "Contents/MacOS/" *app*))
(defparameter *resources*
  (merge-pathnames "Contents/Resources/" *app*))

(defun copy-file (from to)
  (ensure-directories-exist to)
  (uiop:copy-file from to)
  to)

(ensure-directories-exist *macos*)
(ensure-directories-exist *resources*)

;;; 2. Populate directories with necessary files.
(copy-file (merge-pathnames "Info.plist" *here*)
           (merge-pathnames "Contents/Info.plist" *app*))
(copy-file (merge-pathnames "libcl-nextstep.dylib"
                            (asdf:system-source-directory "cl-nextstep"))
           (merge-pathnames "libcl-nextstep.dylib" *macos*))

(format t "~&Dumping ~A~%" (merge-pathnames "Window" *macos*))
(finish-output)

;;; 3. Create and save Lisp executable.
#+sbcl
(sb-ext:save-lisp-and-die (uiop:native-namestring (merge-pathnames "Window" *macos*))
                          :executable t
                          :toplevel #'window:toplevel
                          :purify t)
