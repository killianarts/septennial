;;;; registry.lisp --- Point ASDF at this project, vendored/ and almighty-toki.
;;;;
;;;; `vend repl' registers the whole tree under the current directory, which
;;;; here takes in references/ too.  The scripts in this directory load this
;;;; file first instead.  Run them from the project root.
;;;;
;;;; almighty-toki carries the timezone code (an inlined local-time fork) and
;;;; its zoneinfo database.  Only its root is registered, not its tree: its
;;;; own vendored/ holds an upstream local-time for comparison, which nothing
;;;; here should load.  ALMIGHTY_TOKI names the checkout, if it is not at
;;;; ~/common-lisp/almighty/almighty-toki/.

(require :asdf)

(asdf:initialize-source-registry
 `(:source-registry
   (:directory ,(uiop:getcwd))
   (:tree ,(merge-pathnames "vendored/" (uiop:getcwd)))
   (:directory ,(uiop:ensure-directory-pathname
                 (or (uiop:getenv "ALMIGHTY_TOKI")
                     (merge-pathnames "common-lisp/almighty/almighty-toki/"
                                      (user-homedir-pathname)))))
   :ignore-inherited-configuration))
