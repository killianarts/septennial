;;;; package.lisp --- Tests for the SHEMITTAH facade.
;;;;
;;;; The facade re-exports four packages without using any of them, which
;;;; means its :IMPORT-FROM lists have to stay in step with what those
;;;; packages export.  When they drift, UIOP does not complain: :REEXPORT
;;;; interns a fresh, unbound symbol under the missing name.  These tests turn
;;;; that silent breakage into a failure.

(defpackage #:septennial/package-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:test))

(in-package #:septennial/package-tests)

(def-suite :septennial/package
  :description "The SEPTENNIAL facade re-exports its sub-packages faithfully.")

(in-suite :septennial/package)

(defparameter *sub-packages*
  '("SEPTENNIAL/READINGS" "SEPTENNIAL/FESTIVALS" "SEPTENNIAL/CHART"
    "SEPTENNIAL/SHABBAT")
  "Every package SEPTENNIAL re-exports.")

(defun facade () (find-package "SEPTENNIAL"))

(defun external-symbols (package)
  (let ((syms '()))
    (do-external-symbols (s (find-package package)) (push s syms))
    syms))

(test facade-reexports-every-symbol
  "Each sub-package's external symbols must be present in SEPTENNIAL, external,
and the very same symbol -- not a same-named stand-in."
  (let ((missing '())
        (internal '())
        (reinterned '()))
    (dolist (package *sub-packages*)
      (dolist (symbol (external-symbols package))
        (multiple-value-bind (found status)
            (find-symbol (symbol-name symbol) (facade))
          (cond ((null status) (push (list package symbol) missing))
                ((not (eq found symbol)) (push (list package symbol) reinterned))
                ((not (eq status :external)) (push (list package symbol) internal))))))
    (is (null missing)
        "~d symbol~:p absent from SEPTENNIAL (add to :IMPORT-FROM): ~s" 
        (length missing) missing)
    (is (null reinterned)
        "~d symbol~:p reinterned rather than imported: ~s"
        (length reinterned) reinterned)
    (is (null internal)
        "~d symbol~:p present but not external: ~s"
        (length internal) internal)))

(test facade-exports-nothing-of-its-own
  "SEPTENNIAL should be a pure facade: everything it exports comes from a
sub-package, so nothing is homed in SEPTENNIAL itself."
  (let ((homegrown '()))
    (do-external-symbols (s (facade))
      (when (eq (symbol-package s) (facade))
        (push s homegrown)))
    (is (null homegrown)
        "~d symbol~:p homed in SEPTENNIAL rather than a sub-package: ~s"
        (length homegrown) homegrown)))

(test facade-uses-only-common-lisp
  "The house rule: :USE names CL and nothing else -- in every SEPTENNIAL
package, the facade's sub-packages, the data and the visualization's alike."
  (dolist (package (remove-if-not (lambda (name) (eql 0 (search "SEPTENNIAL" name)))
                                  (mapcar #'package-name (list-all-packages))))
    (let ((used (remove (find-package "COMMON-LISP")
                        (package-use-list (find-package package)))))
      (is (null used)
          "~a uses ~{~a~^, ~}" package (mapcar #'package-name used)))))

(defun source-files (&rest directories)
  "The .lisp files under src/ in DIRECTORIES."
  (loop for directory in directories
        append (directory
                (merge-pathnames "*.lisp" (asdf:system-relative-pathname
                                           "septennial" (format nil "src/~a/" directory))))))

(defun package-names (file prefix)
  "The package names in the top-level forms of FILE that begin PREFIX, a
line at a time -- (uiop:define-package #:name, (defpackage #:name or
(in-package #:name."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          when (and (eql 0 (search prefix line)) (search "#:" line))
            collect (string-right-trim ")" (subseq line (+ 2 (search "#:" line)))))))

(test one-package-per-file
  "Every source file defines exactly one package, and enters no other.  A
facade defines one and enters none."
  (is (< 1 (length (source-files "septennial" "visualization"))))
  (dolist (file (source-files "septennial" "visualization"))
    (let ((defined (append (package-names file "(uiop:define-package")
                           (package-names file "(defpackage")))
          (entered (package-names file "(in-package")))
      (is (= 1 (length defined))
          "~a defines ~d packages: ~s" (file-namestring file) (length defined) defined)
      (is (subsetp entered defined :test #'string-equal)
          "~a enters ~s but defines ~s" (file-namestring file) entered defined))))
