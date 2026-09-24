;;;; utils.lisp --- Arithmetic shared by every calendar.
;;;;
;;;; Ported from the public-domain Common Lisp of ``Calendrical
;;;; Calculations'' by Nachum Dershowitz and Edward M. Reingold,
;;;; Software---Practice & Experience 20(9), 899--928 (1990), and
;;;; ``Calendrical Calculations, II: Three Historical Calendars'' by
;;;; Reingold, Dershowitz and Stewart M. Clamen, ibid. 23(4), 383--404
;;;; (1993).

(uiop:define-package #:calendar/utils
  (:use #:cl)
  (:export #:quotient
           #:adjusted-mod
           #:extract-month
           #:extract-day
           #:extract-year
           #:sum
           #:kday-on-or-before))

(in-package #:calendar/utils)

;;; An "absolute date" (called R.D., rata die, in the later book) is the
;;; number of days elapsed since the onset of Monday, January 1 of year 1
;;; on the proleptic Gregorian calendar.  Absolute date 1 is that Monday;
;;; earlier days are zero or negative.  Every calendar in this system
;;; converts to and from absolute dates, so n calendars need 2n
;;; conversions rather than n(n-1).

(defun quotient (m n)
  "Floor of M/N.  Floor, not truncation, so the formulae stay correct for
absolute dates at or before the epoch."
  (floor m n))

(defun adjusted-mod (m n)
  "Positive remainder of M/N, with N in place of 0."
  (1+ (mod (1- m) n)))

(defun extract-month (date)
  "Month field of DATE = (month day year)."
  (first date))

(defun extract-day (date)
  "Day field of DATE = (month day year)."
  (second date))

(defun extract-year (date)
  "Year field of DATE = (month day year)."
  (third date))

(defmacro sum (expression index initial condition)
  "Sum EXPRESSION for INDEX = INITIAL and successive integers, as long as
CONDITION holds."
  (let ((total (gensym "TOTAL")))
    `(do ((,total 0 (+ ,total ,expression))
          (,index ,initial (1+ ,index)))
         ((not ,condition) ,total))))

(defun kday-on-or-before (date k)
  "Absolute date of the Kday on or before absolute DATE.
K=0 means Sunday, K=1 means Monday, and so on.  Absolute date 1 was a
Monday, so the day of the week of any absolute date is simply (mod date 7)."
  (- date (mod (- date k) 7)))
