;;;; iso.lisp --- The ISO commercial calendar.
;;;;
;;;; Ported from Dershowitz & Reingold; see utils.lisp for the citation.
;;;;
;;;; An ISO date is (week day year).  A calendar week starts on Monday and
;;;; the first calendar week of a year is the one containing January 4.
;;;; ISO counts Sunday as the seventh day of the week; everywhere else in
;;;; this system Sunday is day 0.
;;;;
;;;; Both directions were already free of search loops in the 1990 paper,
;;;; so they are carried over unchanged; ISO inherits the closed-form
;;;; Gregorian conversion through GREGORIAN-FROM-ABSOLUTE.

(uiop:define-package #:calendar/iso
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-year
                #:kday-on-or-before
                #:quotient)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian
                #:gregorian-from-absolute)
  (:export #:absolute-from-iso
           #:iso-from-absolute))

(in-package #:calendar/iso)

(defun absolute-from-iso (date)
  "Absolute date equivalent to ISO DATE = (week day year)."
  (let ((week (first date))
        (day (second date))
        (year (third date)))
    (+ (kday-on-or-before                     ; Days in prior years.
        (absolute-from-gregorian (list 1 4 year)) 1)
       (* 7 (1- week))                        ; Days in prior weeks this year.
       (1- day))))                            ; Prior days this week.

(defun iso-from-absolute (date)
  "ISO (week day year) corresponding to absolute DATE."
  (let* ((approx (extract-year (gregorian-from-absolute (- date 3))))
         (year (if (>= date (absolute-from-iso (list 1 1 (1+ approx))))
                   (1+ approx)
                   approx))
         (week (1+ (quotient (- date (absolute-from-iso (list 1 1 year))) 7)))
         (day (if (= 0 (mod date 7)) 7 (mod date 7))))
    (list week day year)))
