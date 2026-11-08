;;;; readings-registry.lisp --- Point ASDF at this project and almighty-bolt.
;;;;
;;;; Loaded by scripts/readings-app.lisp, and from a REPL that can open a
;;;; window (Sly or SLIME on SBCL), started in the project root:
;;;;
;;;;   (load "scripts/readings-registry.lisp")
;;;;   (asdf:load-system "shemittah-app")
;;;;   (shemittah-app:open-readings)
;;;;
;;;; The registry is scripts/registry.lisp's -- this project, shallowly,
;;;; and its vendored/ -- and then almighty-bolt and its vendored/.  Only
;;;; almighty-bolt's root is registered, not its tree, which would take in
;;;; its examples, benchmarks and apps.  Both vendored/ directories carry
;;;; alexandria and cl-ppcre; this project's come first.  ALMIGHTY_BOLT
;;;; names the almighty-bolt checkout, if it is not at
;;;; ~/common-lisp/almighty/almighty-bolt/.

(require :asdf)

;;; The project's packages use UIOP:DEFINE-PACKAGE's :LOCAL-NICKNAMES, which
;;; the ASDF bundled with Homebrew's SBCL (3.3.1) does not know.  ~/.sbclrc
;;; loads a newer one; do the same here when started without it.
(let ((newer (merge-pathnames "common-lisp/asdf.lisp" (user-homedir-pathname))))
  (when (and (not (uiop:version<= "3.3.4" (asdf:asdf-version))) (probe-file newer))
    (handler-bind ((warning #'muffle-warning))
      (load newer))))

(let ((bolt (uiop:ensure-directory-pathname
             (or (uiop:getenv "ALMIGHTY_BOLT")
                 (merge-pathnames "common-lisp/almighty/almighty-bolt/"
                                  (user-homedir-pathname))))))
  (asdf:initialize-source-registry
   `(:source-registry
     (:directory ,(uiop:getcwd))
     (:tree ,(merge-pathnames "vendored/" (uiop:getcwd)))
     (:directory ,bolt)
     (:tree ,(merge-pathnames "vendored/" bolt))
     :ignore-inherited-configuration)))
