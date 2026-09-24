;;;; Load and run the practice converter from this directory:
;;;;
;;;;   sbcl --load run.lisp
;;;;
;;;; Dependencies live under vendored/. Fetch or refresh them with `vend get`
;;;; from this directory. ASDF is told to look only in this tree.

(require :asdf)

(let ((root (uiop:pathname-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry
   `(:source-registry
     (:tree ,root)
     :ignore-inherited-configuration)))

(asdf:load-system "converter")
(converter:main)
