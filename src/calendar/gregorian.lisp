;;;; gregorian.lisp --- The Gregorian (current civil) calendar.
;;;;
;;;; Ported from Dershowitz & Reingold; see utils.lisp for the citation.
;;;;
;;;; GREGORIAN-FROM-ABSOLUTE here is the closed form from the book
;;;; ``Calendrical Calculations'', not the linear search printed in the
;;;; 1990 paper.

(uiop:define-package #:calendar/gregorian
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:kday-on-or-before
                #:quotient
                #:sum)
  (:export #:gregorian-leap-year
           #:last-day-of-gregorian-month
           #:absolute-from-gregorian
           #:gregorian-year-from-absolute
           #:gregorian-from-absolute
           #:nth-kday))

(in-package #:calendar/gregorian)

(defun gregorian-leap-year (year)
  "True if YEAR is a leap year on the Gregorian calendar."
  (and (= (mod year 4) 0)
       (not (member (mod year 400) '(100 200 300)))))

(defun last-day-of-gregorian-month (month year)
  "Last day in Gregorian MONTH during YEAR."
  (if (and (= month 2) (gregorian-leap-year year))
      29
      (nth (1- month) '(31 28 31 30 31 30 31 31 30 31 30 31))))

(defun absolute-from-gregorian (date)
  "Absolute date equivalent to the Gregorian DATE = (month day year)."
  (let ((month (extract-month date))
        (year (extract-year date)))
    (+ (extract-day date)                     ; Days so far this month.
       (sum (last-day-of-gregorian-month m year) ; Prior months this year.
            m 1 (< m month))
       (* 365 (1- year))                      ; Days in prior years.
       (quotient (1- year) 4)                 ; Julian leap days...
       (- (quotient (1- year) 100))           ; ...minus prior century years...
       (quotient (1- year) 400))))            ; ...plus those divisible by 400.

(defun gregorian-year-from-absolute (date)
  "Gregorian year in which absolute DATE occurs.

Base conversion in the mixed-radix system whose radices are the day counts
of the 400-, 100-, 4- and 1-year Gregorian cycles.  The N100/N1 test picks
out the two boundary cases -- the last day of a leap year, and the last
year of a 400-year cycle -- where the division has run one year past the
end of an over-long cycle."
  (multiple-value-bind (n400 d1) (floor (1- date) 146097)
    (multiple-value-bind (n100 d2) (floor d1 36524)
      (multiple-value-bind (n4 d3) (floor d2 1461)
        (let* ((n1 (floor d3 365))
               (year (+ (* 400 n400) (* 100 n100) (* 4 n4) n1)))
          (if (or (= n100 4) (= n1 4))
              year
              (1+ year)))))))

(defun gregorian-from-absolute (date)
  "Gregorian (month day year) corresponding to absolute DATE.

The year comes from GREGORIAN-YEAR-FROM-ABSOLUTE.  The month is then
recovered arithmetically: once the two short Februaries are corrected for,
Gregorian months run in a regular enough cycle that 12*days/367 recovers
the month index directly."
  (let* ((year (gregorian-year-from-absolute date))
         (prior-days (- date (absolute-from-gregorian (list 1 1 year))))
         (correction (cond ((< date (absolute-from-gregorian (list 3 1 year))) 0)
                           ((gregorian-leap-year year) 1)
                           (t 2)))
         (month (quotient (+ (* 12 (+ prior-days correction)) 373) 367))
         (day (1+ (- date (absolute-from-gregorian (list month 1 year))))))
    (list month day year)))

(defun nth-kday (n k month year)
  "Absolute date of the Nth Kday in Gregorian MONTH, YEAR.
If N<0, the Nth Kday from the end of the month is returned (-1 is the last
Kday, -2 the penultimate, and so on).  K=0 means Sunday, K=1 Monday, etc."
  (if (> n 0)
      (+ (kday-on-or-before                   ; First Kday in month.
          (absolute-from-gregorian (list month 7 year)) k)
         (* 7 (1- n)))                        ; Advance N-1 Kdays.
      (+ (kday-on-or-before                   ; Last Kday in month.
          (absolute-from-gregorian
           (list month (last-day-of-gregorian-month month year) year))
          k)
         (* 7 (1+ n)))))                      ; Go back -N-1 Kdays.
