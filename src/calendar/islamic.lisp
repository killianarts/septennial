;;;; islamic.lisp --- The (arithmetic) Islamic calendar.
;;;;
;;;; Ported from Dershowitz & Reingold; see utils.lisp for the citation.
;;;;
;;;; This is the tabular Islamic calendar: a purely arithmetic 30-year cycle
;;;; of 11 leap years, which approximates but does not reproduce the
;;;; observational calendar actually used to fix religious dates.
;;;;
;;;; ISLAMIC-FROM-ABSOLUTE is closed-form here, not the linear search of the
;;;; 1990 paper.

(uiop:define-package #:calendar/islamic
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:quotient)
  (:export #:islamic-epoch
           #:islamic-leap-year
           #:last-day-of-islamic-month
           #:absolute-from-islamic
           #:islamic-from-absolute))

(in-package #:calendar/islamic)

(defconstant islamic-epoch 227015
  "Absolute date of 1 Muharram of Islamic year 1, i.e. Friday, 16 July 622
on the Julian calendar.")

(defun islamic-leap-year (year)
  "True if YEAR is an Islamic leap year."
  (< (mod (+ 14 (* 11 year)) 30) 11))

(defun last-day-of-islamic-month (month year)
  "Last day in MONTH during YEAR on the Islamic calendar."
  (if (or (oddp month)
          (and (= month 12) (islamic-leap-year year)))
      30
      29))

(defun absolute-from-islamic (date)
  "Absolute date equivalent to the Islamic DATE = (month day year)."
  (let ((month (extract-month date))
        (year (extract-year date)))
    (+ (extract-day date)                     ; Days so far this month.
       (* 29 (1- month))                      ; Days so far...
       (quotient month 2)                     ;            ...this year.
       (* (1- year) 354)                      ; Non-leap days in prior years.
       (quotient (+ 3 (* 11 year)) 30)        ; Leap days in prior years.
       (1- islamic-epoch))))                  ; Days before the calendar starts.

(defun islamic-from-absolute (date)
  "Islamic (month day year) corresponding to absolute DATE.
Returns (0 0 0) for pre-Islamic dates.

Months alternate 30 and 29 days with no exceptions inside a year, and years
run 354 or 355 days on a fixed 30-year cycle, so both the year and the month
fall out of a single division apiece."
  (if (< date islamic-epoch)
      (list 0 0 0)
      (let* ((year (quotient (+ (* 30 (- date islamic-epoch)) 10646) 10631))
             (prior-days (- date (absolute-from-islamic (list 1 1 year))))
             (month (quotient (+ (* 11 prior-days) 330) 325))
             (day (1+ (- date (absolute-from-islamic (list month 1 year))))))
        (list month day year))))
