;;;; Load the design system, from any directory: (load "path/to/almighty-bolt-almighty/load.lisp") at the REPL. `make deps`
;;;; puts the library in vendored/ first.

(require :asdf)
(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(uiop:pathname-directory-pathname *load-truename*))
   :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt-almighty")
