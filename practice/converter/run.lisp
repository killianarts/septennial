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

;; Shell: start the app and exit when it quits.
;; REPL (Sly/SLIME): only load the system; call (converter:main) yourself.
;; Loading this file in a REPL must not swap the main thread or quit.
#+(or slynk swank)
(format t "~&Loaded converter. Call (converter:main) to open the window.~%")
#-(or slynk swank)
(progn
  (converter:main)
  (uiop:quit 0))
