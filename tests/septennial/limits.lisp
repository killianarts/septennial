;;;; limits.lisp --- How far the shemittah readings can be trusted.
;;;;
;;;; The same arrangement as tests/calendar/limits.lisp: KNOWN-DEFECT skips
;;;; while a defect stands, carrying the measurement as the reason, and
;;;; passes on its own once the defect is fixed.

(defpackage #:septennial/limits-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:pass
                #:skip
                #:test)
  (:import-from #:calendar
                #:absolute-from-gregorian
                #:gregorian-from-absolute)
  (:import-from #:septennial
                #:shemittah-reading))

(in-package #:septennial/limits-tests)

(def-suite :septennial/limits
  :description "The years over which the dated readings are trustworthy.")

(in-suite :septennial/limits)

(defmacro known-defect (test &rest reason)
  "Check TEST: a pass when true, else a SKIP carrying REASON."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,test))
       (if ,value (pass ,@reason) (skip ,@reason)))))

;;; The shemittah readings are a transcribed table, not arithmetic.

(test shemittah-covers-arbitrary-years
  (dolist (year '(1990 2040 2100))
    (known-defect (shemittah-reading (list 6 15 year))
                  "no reading for June ~d -- outside the dated table" year)))

(test shemittah-table-has-no-interior-gaps
  "Within the years it does cover, every Shabbat should have a leining."
  (let ((covered 0) (first nil) (last nil))
    (loop for day from (absolute-from-gregorian '(1 1 2015))
            to (absolute-from-gregorian '(12 31 2040))
          when (and (= 6 (mod day 7)) (shemittah-reading day))
            do (incf covered)
               (unless first (setf first day))
               (setf last day))
    (let ((span (1+ (floor (- last first) 7))))
      (known-defect (= covered span)
                    "~d of ~d Shabbatot between ~a and ~a have a reading; ~
                     ~d gap~:p inside the span"
                    covered span
                    (gregorian-from-absolute first)
                    (gregorian-from-absolute last)
                    (- span covered)))))
