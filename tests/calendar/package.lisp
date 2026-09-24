;;;; package.lisp --- Tests for the CALENDAR facade.
;;;;
;;;; The facade re-exports twelve packages without using any of them, which
;;;; means its :IMPORT-FROM lists have to stay in step with what those
;;;; packages export.  When they drift, UIOP does not complain: :REEXPORT
;;;; interns a fresh, unbound symbol under the missing name.  These tests turn
;;;; that silent breakage into a failure.

(defpackage #:calendar/package-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:test))

(in-package #:calendar/package-tests)

(def-suite :calendar/package
  :description "The CALENDAR facade re-exports its sub-packages faithfully.")

(in-suite :calendar/package)

(defparameter *sub-packages*
  '("CALENDAR/UTILS" "CALENDAR/GREGORIAN" "CALENDAR/ISO" "CALENDAR/JULIAN"
    "CALENDAR/ISLAMIC" "CALENDAR/HEBREW" "CALENDAR/MAYAN" "CALENDAR/FRENCH"
    "CALENDAR/OLD-HINDU" "CALENDAR/HOLIDAYS" "CALENDAR/SOLAR"
    "CALENDAR/REST-DAYS")
  "Every package CALENDAR re-exports.")

(defun facade () (find-package "CALENDAR"))

(defun external-symbols (package)
  (let ((syms '()))
    (do-external-symbols (s (find-package package)) (push s syms))
    syms))

(test facade-reexports-every-symbol
  "Each sub-package's external symbols must be present in CALENDAR, external,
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
        "~d symbol~:p absent from CALENDAR (add to :IMPORT-FROM): ~s" 
        (length missing) missing)
    (is (null reinterned)
        "~d symbol~:p reinterned rather than imported: ~s"
        (length reinterned) reinterned)
    (is (null internal)
        "~d symbol~:p present but not external: ~s"
        (length internal) internal)))

(test facade-exports-nothing-of-its-own
  "CALENDAR should be a pure facade: everything it exports comes from a
sub-package, so nothing is homed in CALENDAR itself."
  (let ((homegrown '()))
    (do-external-symbols (s (facade))
      (when (eq (symbol-package s) (facade))
        (push s homegrown)))
    (is (null homegrown)
        "~d symbol~:p homed in CALENDAR rather than a sub-package: ~s"
        (length homegrown) homegrown)))

(test facade-uses-only-common-lisp
  "The house rule: :USE names CL and nothing else."
  (dolist (package (cons "CALENDAR" *sub-packages*))
    (let ((used (remove (find-package "COMMON-LISP")
                        (package-use-list (find-package package)))))
      (is (null used)
          "~a uses ~{~a~^, ~}" package (mapcar #'package-name used)))))
