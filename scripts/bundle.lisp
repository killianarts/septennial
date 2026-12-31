;;;; bundle.lisp --- Run almighty-bolt's bundler on bundle.sexp.
;;;;
;;;;   sbcl --script scripts/bundle.lisp macos bundle.sexp
;;;;
;;;; Run from the project root.  The other commands, such as `doctor', are in
;;;; vendored/almighty-bolt/docs/bundling.md.  That library's own script looks
;;;; for systems only in its own directory, and it needs cffi from vendored/.

(require :asdf)
(load (merge-pathnames "scripts/registry.lisp" (uiop:getcwd)))

(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "almighty-bolt/bundle"))

(uiop:quit (uiop:symbol-call :almighty-bolt/bundle/cli :main (rest sb-ext:*posix-argv*)))
