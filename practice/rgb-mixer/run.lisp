;;;; Load and run the practice RGB mixer from this directory:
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

(asdf:load-system "rgb-mixer")

;; Shell: start the app and exit when it quits.
;; REPL (Sly/SLIME): only load the system; call (rgb-mixer:main) yourself.
;; Loading this file in a REPL must not swap the main thread or quit.
#+(or slynk swank)
(format t "~&Loaded rgb-mixer. Call (rgb-mixer:main) to open the window.~%")
#-(or slynk swank)
(progn
  (rgb-mixer:main)
  (uiop:quit 0))
