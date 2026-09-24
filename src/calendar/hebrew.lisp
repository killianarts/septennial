;;;; hebrew.lisp --- The Hebrew calendar.
;;;;
;;;; Ported from Dershowitz & Reingold; see utils.lisp for the citation.
;;;;
;;;; Months are numbered from Nisan (1), but the year number changes at
;;;; Tishri (7), so a Hebrew year runs 7,8,...,12 or 13, then 1,...,6.
;;;;
;;;;   1 Nisan     5 Av        9 Kislev   13 Adar II
;;;;   2 Iyyar     6 Elul     10 Teveth
;;;;   3 Sivan     7 Tishri   11 Shevat
;;;;   4 Tammuz    8 Heshvan  12 Adar / Adar I
;;;;
;;;; Unlike the Gregorian, Julian and Islamic calendars, the Hebrew year
;;;; admits no closed form: the four postponement rules (dechiyot) applied
;;;; to the molad are not arithmetic in the day count.  What the book
;;;; improves on the 1990 paper is the *approximation*.  The paper divides
;;;; by 366, which for a modern date lands about twelve years low and costs
;;;; a dozen iterations; using the exact mean year of 35975351/98496 days
;;;; lands within one year for any date, so the loop below runs at most
;;;; twice.

(uiop:define-package #:calendar/hebrew
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:quotient
                #:sum)
  (:export #:hebrew-epoch
           #:hebrew-month-name
           #:mean-hebrew-year
           #:hebrew-leap-year
           #:last-month-of-hebrew-year
           #:last-day-of-hebrew-month
           #:hebrew-calendar-elapsed-days
           #:hebrew-new-year
           #:days-in-hebrew-year
           #:long-heshvan
           #:short-kislev
           #:absolute-from-hebrew
           #:hebrew-from-absolute))

(in-package #:calendar/hebrew)

(defconstant hebrew-epoch -1373427
  "Absolute date of 1 Tishri of Hebrew year 1, i.e. Monday, 7 October 3761
B.C.E. on the Julian calendar.")

(defconstant mean-hebrew-year 35975351/98496
  "Mean length of a Hebrew year in days: 235 mean lunar months of
29d 12h 793p spread over each 19-year Metonic cycle.")

(defun hebrew-leap-year (year)
  "True if YEAR is a leap year on the Hebrew calendar, i.e. one of the
seven years in each 19-year cycle that carry a second Adar."
  (< (mod (1+ (* 7 year)) 19) 7))

(defun last-month-of-hebrew-year (year)
  "Last month of Hebrew YEAR: Adar II (13) in a leap year, Adar (12) otherwise."
  (if (hebrew-leap-year year) 13 12))

(defun hebrew-calendar-elapsed-days (year)
  "Number of days elapsed from the Sunday prior to the start of the Hebrew
calendar to the mean conjunction (molad) of Tishri of Hebrew YEAR, after the
four postponement rules have been applied."
  (let* ((months-elapsed
           (+ (* 235 (quotient (1- year) 19))   ; Months in complete cycles.
              (* 12 (mod (1- year) 19))         ; Regular months this cycle.
              (quotient (1+ (* 7 (mod (1- year) 19))) 19))) ; Leap months.
         ;; The direct forms
         ;;   parts-elapsed = 5604 + 13753*months-elapsed
         ;;   day           = 1 + 29*months-elapsed + parts-elapsed/25920
         ;;   parts         = parts-elapsed mod 25920
         ;; are correct but overflow 32-bit fixnums.  These are equivalent.
         (parts-elapsed (+ 204 (* 793 (mod months-elapsed 1080))))
         (hours-elapsed (+ 5
                           (* 12 months-elapsed)
                           (* 793 (quotient months-elapsed 1080))
                           (quotient parts-elapsed 1080)))
         (day (+ 1                             ; Conjunction day.
                 (* 29 months-elapsed)
                 (quotient hours-elapsed 24)))
         (parts (+ (* 1080 (mod hours-elapsed 24)) ; Conjunction parts.
                   (mod parts-elapsed 1080)))
         (alternative-day
           (if (or (>= parts 19440)            ; Molad zaken: new moon at or
                                               ; after midday.
                   (and (= (mod day 7) 2)      ; GaTaRaD: Tuesday...
                        (>= parts 9924)        ; ...at 9h 204p or later...
                        (not (hebrew-leap-year year))) ; ...of a common year.
                   (and (= (mod day 7) 1)      ; BeTU'TaKPaT: Monday...
                        (>= parts 16789)       ; ...at 15h 589p or later...
                        (hebrew-leap-year (1- year)))) ; ...ending a leap year.
               (1+ day)                        ; Postpone one day.
               day)))
    (if (member (mod alternative-day 7) '(0 3 5)) ; Lo ADU rosh: Rosh HaShanah
        (1+ alternative-day)                      ; may not fall on Sunday,
        alternative-day)))                        ; Wednesday or Friday.

(defun hebrew-new-year (year)
  "Absolute date of 1 Tishri of Hebrew YEAR."
  (+ hebrew-epoch -1 (hebrew-calendar-elapsed-days year)))

(defun days-in-hebrew-year (year)
  "Number of days in Hebrew YEAR: 353, 354, 355, 383, 384 or 385."
  (- (hebrew-new-year (1+ year)) (hebrew-new-year year)))

(defun long-heshvan (year)
  "True if Heshvan is long (30 days) in Hebrew YEAR."
  (= (mod (days-in-hebrew-year year) 10) 5))

(defun short-kislev (year)
  "True if Kislev is short (29 days) in Hebrew YEAR."
  (= (mod (days-in-hebrew-year year) 10) 3))

(defun last-day-of-hebrew-month (month year)
  "Last day of MONTH in Hebrew YEAR."
  (if (or (member month '(2 4 6 10 13))
          (and (= month 12) (not (hebrew-leap-year year)))
          (and (= month 8) (not (long-heshvan year)))
          (and (= month 9) (short-kislev year)))
      29
      30))

(defun absolute-from-hebrew (date)
  "Absolute date of the Hebrew DATE = (month day year)."
  (let ((month (extract-month date))
        (day (extract-day date))
        (year (extract-year date)))
    (+ day                                    ; Days so far this month.
       (if (< month 7)                        ; Before Tishri: add the months
           ;; from Tishri to the end of the year, then Nisan to here.
           (+ (sum (last-day-of-hebrew-month m year)
                   m 7 (<= m (last-month-of-hebrew-year year)))
              (sum (last-day-of-hebrew-month m year)
                   m 1 (< m month)))
           ;; Tishri or later: just the months since Tishri.
           (sum (last-day-of-hebrew-month m year) m 7 (< m month)))
       (hebrew-new-year year)                 ; Days in prior years.
       -1)))

(defun hebrew-from-absolute (date)
  "Hebrew (month day year) corresponding to absolute DATE."
  (let* ((approx (1+ (quotient (- date hebrew-epoch) mean-hebrew-year)))
         (year (do ((y (1- approx) (1+ y)))   ; At most two iterations.
                   ((> (hebrew-new-year (1+ y)) date) y)))
         (start (if (< date (absolute-from-hebrew (list 1 1 year)))
                    7                          ; Search from Tishri.
                    1))                        ; Search from Nisan.
         (month (+ start
                   (sum 1 m start
                        (> date (absolute-from-hebrew
                                 (list m (last-day-of-hebrew-month m year)
                                       year))))))
         (day (1+ (- date (absolute-from-hebrew (list month 1 year))))))
    (list month day year)))

;;; Hebrew month names, for display.  Months run from Nisan (1); in a leap
;;; year 12 is Adar I and 13 is Adar II, and in an ordinary year 12 is plain
;;; Adar.

(defparameter *hebrew-month-names*
  #("" "Nisan" "Iyyar" "Sivan" "Tammuz" "Av" "Elul"
    "Tishri" "Heshvan" "Kislev" "Teveth" "Shevat" "Adar" "Adar II"))

(defun hebrew-month-name (month year)
  "Name of Hebrew MONTH in YEAR.  Month 12 is Adar I only in a leap year."
  (cond ((and (= month 12) (hebrew-leap-year year)) "Adar I")
        (t (aref *hebrew-month-names* month))))
