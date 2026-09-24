;;;; Load the practice RGB mixer from this directory, then open a window:
;;;;
;;;;   sbcl --dynamic-space-size 4096 --load dev.lisp
;;;;
;;;; Dependencies live under vendored/. Fetch or refresh them with `vend get`
;;;; from this directory. ASDF is told to look only in this tree.

(require :asdf)

(let ((root (uiop:pathname-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry
   `(:source-registry
     (:tree ,root)
     :ignore-inherited-configuration)))

(asdf:load-system "rgb-mixer")
(rgb-mixer:main)
