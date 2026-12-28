;;;; readings-app.lisp --- Open the septennial cycle readings window.
;;;;
;;;;   sbcl --load scripts/readings-app.lisp
;;;;
;;;; Run from the project root.  Closing the window ends the process.  For
;;;; a REPL, see scripts/registry.lisp.

(require :asdf)
(load (merge-pathnames "scripts/registry.lisp" (uiop:getcwd)))

(asdf:load-system "shemittah-app")

(uiop:symbol-call :shemittah-app :run-readings)
