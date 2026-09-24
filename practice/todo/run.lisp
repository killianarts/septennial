;;;; Load and run the practice to-do list from this directory:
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

(asdf:load-system "todo")

;; Shell: start the app and exit when it quits.
;; REPL (Sly/SLIME): only load the system; call (todo:main) yourself.
;; Loading this file in a REPL must not swap the main thread or quit.
#+(or slynk swank)
(format t "~&Loaded todo. Call (todo:main) to open the window.~%")
#-(or slynk swank)
(progn
  (todo:main)
  (uiop:quit 0))
