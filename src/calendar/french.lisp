;;;; french.lisp --- The French Revolutionary calendar.
;;;;
;;;; Ported from Dershowitz, Reingold & Clamen; see utils.lisp for the
;;;; citation.
;;;;
;;;; Twelve 30-day months followed by five or six complementary days
;;;; (month 13).  The leap rule is not a rule at all for the years the
;;;; calendar was actually in force -- years 3, 7 and 11 were leap by
;;;; decree, 15 and 20 were anticipated, and everything past 20 follows a
;;;; proposed Gregorian-like rule with an extra 4000-year correction.  That
;;;; irregularity is why the year here is still found by stepping rather
;;;; than by arithmetic; the approximation is within a year, so the loop
;;;; runs at most once.

(uiop:define-package #:calendar/french
  (:use #:cl)
  (:import-from #:calendar/utils
                #:quotient
                #:sum)
  (:export #:french-epoch
           #:french-leap-year
           #:french-last-day-of-month
           #:absolute-from-french
           #:french-from-absolute))

(in-package #:calendar/french)

(defconstant french-epoch 654415
  "Absolute date of 1 Vendemiaire of French Revolutionary year 1, i.e.
22 September 1792 on the Gregorian calendar.")

(defun french-leap-year (year)
  "True if YEAR is a leap year on the French Revolutionary calendar."
  (or (member year '(3 7 11))                 ; Actual.
      (member year '(15 20))                  ; Anticipated.
      (and (> year 20)                        ; Proposed.
           (= 0 (mod year 4))
           (not (member (mod year 400) '(100 200 300)))
           (not (= 0 (mod year 4000))))))

(defun french-last-day-of-month (month year)
  "Last day of MONTH in YEAR on the French Revolutionary calendar."
  (cond ((< month 13) 30)
        ((french-leap-year year) 6)
        (t 5)))

(defun absolute-from-french (date)
  "Absolute date of the French Revolutionary DATE = (month day year)."
  (let ((month (first date))
        (day (second date))
        (year (third date)))
    (+ (1- french-epoch)                      ; Days before the calendar starts.
       (* 365 (1- year))                      ; Days in prior years.
       (if (< year 20)                        ; Leap days in prior years:
           (quotient year 4)                  ; actual and anticipated practice.
           ;; Proposed rule; there were 4 leap years before year 20.
           (+ (quotient (1- year) 4)
              (- (quotient (1- year) 100))
              (quotient (1- year) 400)
              (- (quotient (1- year) 4000))))
       (* 30 (1- month))                      ; Days in prior months this year.
       day)))                                 ; Days so far this month.

(defun french-from-absolute (date)
  "French Revolutionary (month day year) of absolute DATE.
Returns NIL for dates before the French Revolution."
  (when (>= date french-epoch)
    (let* ((approx (quotient (- date (1- french-epoch)) 366))
           (year (+ approx
                    (sum 1 y approx
                         (>= date (absolute-from-french (list 1 1 (1+ y)))))))
           (month (1+ (sum 1 m 1
                           (> date (absolute-from-french
                                    (list m (french-last-day-of-month m year)
                                          year))))))
           (day (1+ (- date (absolute-from-french (list month 1 year))))))
      (list month day year))))
