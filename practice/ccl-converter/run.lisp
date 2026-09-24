;;;; Load and run the CCL converter from this directory:
;;;;
;;;;   make run
;;;;
;;;; This file runs in CCL's listener thread.  MAIN hands the main thread to
;;;; AppKit and returns, so the listener waits here.  Quitting the app ends
;;;; the whole process.
(require :asdf)

(let ((root (uiop:pathname-directory-pathname *load-truename*)))
  (asdf:initialize-source-registry
   `(:source-registry
     (:tree ,root)
     :ignore-inherited-configuration)))

(load (merge-pathnames "converter.lisp" *load-truename*))
(ccl-converter:main)
(loop (sleep 3600))
