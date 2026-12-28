;;;; registry.lisp --- Point ASDF at this project and vendored/, nothing else.
;;;;
;;;; `vend repl' registers the whole tree under the current directory, which
;;;; here takes in references/ too.  The scripts in this directory load this
;;;; file first instead.  Run them from the project root.

(require :asdf)

;;; The packages use UIOP:DEFINE-PACKAGE's :LOCAL-NICKNAMES, which the ASDF
;;; bundled with Homebrew's SBCL (3.3.1) does not know.  ~/.sbclrc loads a
;;; newer one; do the same here when started without it.
(let ((newer (merge-pathnames "common-lisp/asdf.lisp" (user-homedir-pathname))))
  (when (and (not (uiop:version<= "3.3.4" (asdf:asdf-version))) (probe-file newer))
    (handler-bind ((warning #'muffle-warning))
      (load newer))))

(asdf:initialize-source-registry
 `(:source-registry
   (:directory ,(uiop:getcwd))
   (:tree ,(merge-pathnames "vendored/" (uiop:getcwd)))
   :ignore-inherited-configuration))
