;;;; registry.lisp --- Point ASDF at this project and vendored/, nothing else.
;;;;
;;;; `vend repl' registers the whole tree under the current directory, which
;;;; here takes in references/ too.  The scripts in this directory load this
;;;; file first instead.  Run them from the project root.

(require :asdf)

(asdf:initialize-source-registry
 `(:source-registry
   (:directory ,(uiop:getcwd))
   (:tree ,(merge-pathnames "vendored/" (uiop:getcwd)))
   :ignore-inherited-configuration))
