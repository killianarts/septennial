;;;; Dump RGBMixer.app.  From this directory:
;;;;
;;;;   sbcl --dynamic-space-size 4096 --disable-debugger --load build.lisp
;;;;
;;;; Dependencies live under vendored/. ASDF is told to look only in this tree.

(require :asdf)

(defparameter *here*
  (uiop:pathname-directory-pathname *load-truename*))

(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,*here*)
   :ignore-inherited-configuration))

(asdf:load-system "rgb-mixer")

(defparameter *app*
  (merge-pathnames "RGBMixer.app/" *here*))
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
(copy-file (merge-pathnames "Info.plist" *here*)
           (merge-pathnames "Contents/Info.plist" *app*))
(copy-file (merge-pathnames "libcl-nextstep.dylib"
                            (asdf:system-source-directory "cl-nextstep"))
           (merge-pathnames "libcl-nextstep.dylib" *macos*))

(format t "~&Dumping ~A~%" (merge-pathnames "RGBMixer" *macos*))
(finish-output)

#+sbcl
(sb-ext:save-lisp-and-die (uiop:native-namestring (merge-pathnames "RGBMixer" *macos*))
                          :executable t
                          :toplevel #'rgb-mixer:toplevel
                          :purify t)
