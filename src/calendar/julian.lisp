;;;; julian.lisp --- The Julian (old civil) calendar.
;;;;
;;;; Ported from Dershowitz & Reingold; see utils.lisp for the citation.
;;;;
;;;; JULIAN-FROM-ABSOLUTE is closed-form here, not the linear search of the
;;;; 1990 paper.
;;;;
;;;; Note: like the paper -- and unlike the later book -- this calendar has
;;;; a year 0, and treats it as a leap year.  Julian 1 January 1 is absolute
;;;; date -1, two days before the proleptic Gregorian 1 January 1.

(uiop:define-package #:calendar/julian
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:quotient
                #:sum)
  (:export #:julian-epoch
           #:julian-leap-year
           #:last-day-of-julian-month
           #:absolute-from-julian
           #:julian-year-from-absolute
           #:julian-from-absolute))

(in-package #:calendar/julian)

(defconstant julian-epoch -1
  "Absolute date of 1 January of Julian year 1.")

(defun julian-leap-year (year)
  "True if YEAR is a leap year on the Julian calendar."
  (= (mod year 4) 0))

(defun last-day-of-julian-month (month year)
  "Last day in Julian MONTH during YEAR."
  (if (and (= month 2) (julian-leap-year year))
      29
      (nth (1- month) '(31 28 31 30 31 30 31 31 30 31 30 31))))

(defun absolute-from-julian (date)
  "Absolute date equivalent to the Julian DATE = (month day year)."
  (let ((month (extract-month date))
        (year (extract-year date)))
    (+ (extract-day date)                     ; Days so far this month.
       (sum (last-day-of-julian-month m year) ; Prior months this year.
            m 1 (< m month))
       (* 365 (1- year))                      ; Days in prior years.
       (quotient (1- year) 4)                 ; Leap days in prior years.
       (1- julian-epoch))))                   ; Days before absolute date 1.

(defun julian-year-from-absolute (date)
  "Julian year in which absolute DATE occurs.

The Gregorian mixed-radix conversion with the century corrections dropped:
the Julian calendar is a plain 1461-day four-year cycle.  N1 reaches 4 only
on 31 December of a leap year, where the division has run one year long."
  (multiple-value-bind (n4 d1) (floor (- date julian-epoch) 1461)
    (let* ((n1 (floor d1 365))
           (year (+ (* 4 n4) n1)))
      (if (= n1 4)
          year
          (1+ year)))))

(defun julian-from-absolute (date)
  "Julian (month day year) corresponding to absolute DATE."
  (let* ((year (julian-year-from-absolute date))
         (prior-days (- date (absolute-from-julian (list 1 1 year))))
         (correction (cond ((< date (absolute-from-julian (list 3 1 year))) 0)
                           ((julian-leap-year year) 1)
                           (t 2)))
         (month (quotient (+ (* 12 (+ prior-days correction)) 373) 367))
         (day (1+ (- date (absolute-from-julian (list month 1 year))))))
    (list month day year)))
