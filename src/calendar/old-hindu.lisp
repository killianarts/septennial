;;;; old-hindu.lisp --- The Old Hindu solar and lunisolar calendars.
;;;;
;;;; Ported from Dershowitz, Reingold & Clamen; see utils.lisp for the
;;;; citation.
;;;;
;;;; These are the mean (arithmetic) calendars of the Arya Siddhanta, not
;;;; the modern true calendars: the sun and moon are taken to move at
;;;; constant rates, so every date is exact rational arithmetic.  Because
;;;; those rates are irrational with respect to the day, there is no
;;;; closed-form inverse for the lunisolar calendar; the day-by-day step in
;;;; ABSOLUTE-FROM-OLD-HINDU-LUNAR is inherent, and short.

(uiop:define-package #:calendar/old-hindu
  (:use #:cl)
  (:import-from #:calendar/utils
                #:adjusted-mod
                #:quotient
                #:sum)
  (:export #:solar-sidereal-year
           #:solar-month
           #:lunar-sidereal-month
           #:lunar-synodic-month
           #:solar-longitude
           #:zodiac
           #:old-hindu-solar-from-absolute
           #:absolute-from-old-hindu-solar
           #:lunar-longitude
           #:lunar-phase
           #:new-moon
           #:old-hindu-lunar-from-absolute
           #:old-hindu-lunar-precedes
           #:absolute-from-old-hindu-lunar))

(in-package #:calendar/old-hindu)

(defconstant solar-sidereal-year (+ 365 279457/1080000))
(defconstant solar-month (/ solar-sidereal-year 12))
(defconstant lunar-sidereal-month (+ 27 4644439/14438334))
(defconstant lunar-synodic-month (+ 29 7087771/13358334))

(defun solar-longitude (days)
  "Mean sidereal longitude of the sun, in degrees, at date and fraction of
day DAYS."
  (* (mod (/ days solar-sidereal-year) 1) 360))

(defun zodiac (days)
  "Zodiacal sign of the sun, an integer in 1..12, for date and fraction of
day DAYS."
  (1+ (quotient (solar-longitude days) 30)))

(defun old-hindu-solar-from-absolute (date)
  "Old Hindu solar (month day year) of absolute DATE."
  (let* ((hdate (+ date 1132959 1/4))         ; Sunrise on the Hindu date.
         (year (quotient hdate solar-sidereal-year))
         (month (zodiac hdate))
         (day (1+ (floor (mod hdate solar-month)))))
    (list month day year)))

(defun absolute-from-old-hindu-solar (date)
  "Absolute date corresponding to the Old Hindu solar DATE = (month day year)."
  (let ((month (first date))
        (day (second date))
        (year (third date)))
    (floor (+ (* year solar-sidereal-year)    ; Days in elapsed years.
              (* (1- month) solar-month)      ; Days in elapsed months.
              day -1/4                        ; Whole days until midnight.
              -1132959))))                    ; Days before absolute day 0.

(defun lunar-longitude (days)
  "Mean sidereal longitude of the moon, in degrees, at date and fraction of
day DAYS."
  (* (mod (/ days lunar-sidereal-month) 1) 360))

(defun lunar-phase (days)
  "Longitudinal distance between the sun and the moon, an integer in 1..30,
at date and fraction of day DAYS."
  (1+ (quotient (mod (- (lunar-longitude days) (solar-longitude days)) 360)
                12)))

(defun new-moon (days)
  "Time of the most recent mean conjunction at or before date and fraction
of day DAYS."
  (- days (mod days lunar-synodic-month)))

(defun old-hindu-lunar-from-absolute (date)
  "Old Hindu lunar (month leapmonth day year) of absolute DATE."
  (let* ((hdate (+ date 1132959))             ; Hindu date.
         (sunrise (+ hdate 1/4))              ; Sunrise on that day.
         (last-new-moon (new-moon sunrise))
         (next-new-moon (+ last-new-moon lunar-synodic-month))
         (day (lunar-phase sunrise))          ; Day of month.
         (month (adjusted-mod (1+ (zodiac last-new-moon)) 12))
         (leapmonth (= (zodiac last-new-moon) ; True if next month is the same.
                       (zodiac next-new-moon)))
         (next-month (+ next-new-moon         ; Beginning of the next month.
                        (if leapmonth lunar-synodic-month 0)))
         (year (quotient next-month solar-sidereal-year)))
    (list month leapmonth day year)))

(defun old-hindu-lunar-precedes (date1 date2)
  "True if Old Hindu lunar DATE1 precedes DATE2."
  (let ((month1 (first date1)) (month2 (first date2))
        (leap1 (second date1)) (leap2 (second date2))
        (day1 (third date1)) (day2 (third date2))
        (year1 (fourth date1)) (year2 (fourth date2)))
    (or (< year1 year2)
        (and (= year1 year2)
             (or (< month1 month2)
                 (and (= month1 month2)
                      (or (and leap1 (not leap2))
                          (and (equal leap1 leap2) (< day1 day2)))))))))

(defun absolute-from-old-hindu-lunar (date)
  "Absolute date corresponding to the Old Hindu lunar DATE
 (month leapmonth day year).  Returns NIL if no such date exists."
  (let* ((years (fourth date))                ; Elapsed years.
         (months (- (first date) 2))          ; Elapsed whole months, less a
                                              ; month for the possible offset
                                              ; between solar and lunar years.
         (approx (+ (floor (* years solar-sidereal-year))
                    (floor (* months lunar-synodic-month))
                    -1132959))                ; Approximate date from below.
         (try (+ approx                       ; Step forward to the date,
                 (sum 1 i approx              ; or just past it.
                      (old-hindu-lunar-precedes
                       (old-hindu-lunar-from-absolute i) date)))))
    (when (equal (old-hindu-lunar-from-absolute try) date)
      try)))
