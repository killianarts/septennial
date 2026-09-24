;;;; holidays.lisp --- Secular and religious holidays, as absolute dates.
;;;;
;;;; Ported from Dershowitz & Reingold; see utils.lisp for the citation.
;;;;
;;;; Every function here works entirely in absolute dates, which is the
;;;; point of the pivot representation: a holiday fixed on one calendar can
;;;; be asked about in the terms of another without either calendar knowing
;;;; the other exists.

(uiop:define-package #:calendar/holidays
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:kday-on-or-before
                #:quotient)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian
                #:nth-kday)
  (:import-from #:calendar/julian
                #:absolute-from-julian
                #:julian-from-absolute)
  (:import-from #:calendar/islamic
                #:absolute-from-islamic
                #:islamic-from-absolute)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-leap-year
                #:last-month-of-hebrew-year
                #:long-heshvan
                #:short-kislev)
  (:export #:independence-day
           #:labor-day
           #:memorial-day
           #:daylight-savings-start
           #:daylight-savings-end
           #:christmas
           #:advent
           #:epiphany
           #:eastern-orthodox-christmas
           #:nicaean-rule-easter
           #:easter
           #:pentecost
           #:islamic-date
           #:mulad-al-nabi
           #:yom-kippur
           #:passover
           #:purim
           #:ta-anit-esther
           #:tisha-b-av
           #:hebrew-birthday
           #:yahrzeit))

(in-package #:calendar/holidays)

;;; American secular holidays.

(defun independence-day (year)
  "Absolute date of American Independence Day in Gregorian YEAR."
  (absolute-from-gregorian (list 7 4 year)))

(defun labor-day (year)
  "Absolute date of American Labor Day in Gregorian YEAR."
  (nth-kday 1 1 9 year))                      ; First Monday in September.

(defun memorial-day (year)
  "Absolute date of American Memorial Day in Gregorian YEAR."
  (nth-kday -1 1 5 year))                     ; Last Monday in May.

(defun daylight-savings-start (year)
  "Absolute date of the start of American daylight savings time in Gregorian
YEAR, under the rule in force when this was written (first Sunday in April)."
  (nth-kday 1 0 4 year))

(defun daylight-savings-end (year)
  "Absolute date of the end of American daylight savings time in Gregorian
YEAR, under the rule in force when this was written (last Sunday in October)."
  (nth-kday -1 0 10 year))

;;; Christian holidays.

(defun christmas (year)
  "Absolute date of Christmas in Gregorian YEAR."
  (absolute-from-gregorian (list 12 25 year)))

(defun advent (year)
  "Absolute date of Advent in Gregorian YEAR."
  (kday-on-or-before (absolute-from-gregorian (list 12 3 year)) 0))

(defun epiphany (year)
  "Absolute date of Epiphany in Gregorian YEAR."
  (+ 12 (christmas year)))

(defun eastern-orthodox-christmas (year)
  "List of zero, one or two absolute dates of Eastern Orthodox Christmas in
Gregorian YEAR.  Julian 25 December drifts, so a Gregorian year can contain
either none or two of them."
  (let* ((jan1 (absolute-from-gregorian (list 1 1 year)))
         (dec31 (absolute-from-gregorian (list 12 31 year)))
         (y (extract-year (julian-from-absolute jan1)))
         (c1 (absolute-from-julian (list 12 25 y)))
         (c2 (absolute-from-julian (list 12 25 (1+ y)))))
    (append (when (<= jan1 c1 dec31) (list c1))
            (when (<= jan1 c2 dec31) (list c2)))))

(defun nicaean-rule-easter (year)
  "Absolute date of Easter in Julian YEAR, by the rule of the Council of
Nicaea."
  (let* ((shifted-epact                       ; Age of the moon for April 5.
           (mod (+ 14 (* 11 (mod year 19))) 30))
         (paschal-moon                        ; Day after the full moon on or
           (- (absolute-from-julian (list 4 19 year)) ; after March 21.
              shifted-epact)))
    (kday-on-or-before (+ paschal-moon 7) 0))) ; The following Sunday.

(defun easter (year)
  "Absolute date of Easter in Gregorian YEAR."
  (let* ((century (1+ (quotient year 100)))
         (shifted-epact                       ; Age of the moon for April 5...
           (mod (+ 14
                   (* 11 (mod year 19))       ; ...by the Nicaean rule,
                   ;; ...corrected for the Gregorian century rule...
                   (- (quotient (* 3 century) 4))
                   ;; ...and for the Metonic cycle's inaccuracy.
                   (quotient (+ 5 (* 8 century)) 25)
                   (* 30 century))            ; Keeps the value positive.
                30))
         (adjusted-epact                      ; Adjust for the 29.5-day month.
           (if (or (= shifted-epact 0)
                   (and (= shifted-epact 1) (< 10 (mod year 19))))
               (1+ shifted-epact)
               shifted-epact))
         (paschal-moon
           (- (absolute-from-gregorian (list 4 19 year)) adjusted-epact)))
    (kday-on-or-before (+ paschal-moon 7) 0)))

(defun pentecost (year)
  "Absolute date of Pentecost in Gregorian YEAR."
  (+ 49 (easter year)))

;;; Islamic holidays.

(defun islamic-date (month day year)
  "List of the absolute dates of Islamic MONTH, DAY that occur in Gregorian
YEAR.  The Islamic year is shorter, so there can be two."
  (let* ((jan1 (absolute-from-gregorian (list 1 1 year)))
         (dec31 (absolute-from-gregorian (list 12 31 year)))
         (y (extract-year (islamic-from-absolute jan1))))
    (loop for candidate in (list (absolute-from-islamic (list month day y))
                                 (absolute-from-islamic (list month day (1+ y)))
                                 (absolute-from-islamic (list month day (+ 2 y))))
          when (<= jan1 candidate dec31) collect candidate)))

(defun mulad-al-nabi (year)
  "List of absolute dates of Mulad-al-Nabi occurring in Gregorian YEAR."
  (islamic-date 3 12 year))

;;; Jewish holidays.

(defun yom-kippur (year)
  "Absolute date of Yom Kippur occurring in Gregorian YEAR."
  (absolute-from-hebrew (list 7 10 (+ year 3761))))

(defun passover (year)
  "Absolute date of Passover occurring in Gregorian YEAR."
  (absolute-from-hebrew (list 1 15 (+ year 3760))))

(defun purim (year)
  "Absolute date of Purim occurring in Gregorian YEAR."
  (absolute-from-hebrew
   (list (last-month-of-hebrew-year (+ year 3760)) ; Adar or Adar II.
         14
         (+ year 3760))))

(defun ta-anit-esther (year)
  "Absolute date of Ta'anit Esther occurring in Gregorian YEAR."
  (let ((purim-date (purim year)))
    (if (= (mod purim-date 7) 0)              ; Purim on Sunday:
        (- purim-date 3)                      ; the prior Thursday,
        (1- purim-date))))                    ; else the previous day.

(defun tisha-b-av (year)
  "Absolute date of Tisha B'Av occurring in Gregorian YEAR."
  (let ((ninth-of-av (absolute-from-hebrew (list 5 9 (+ year 3760)))))
    (if (= (mod ninth-of-av 7) 6)             ; If it falls on Saturday,
        (1+ ninth-of-av)                      ; postpone to Sunday.
        ninth-of-av)))

(defun hebrew-birthday (birthdate year)
  "Absolute date of the anniversary of Hebrew BIRTHDATE occurring in Hebrew
YEAR."
  (let ((birth-day (extract-day birthdate))
        (birth-month (extract-month birthdate))
        (birth-year (extract-year birthdate)))
    (if (= birth-month (last-month-of-hebrew-year birth-year))
        ;; Adar in a common year, or Adar II in a leap year: use the same day
        ;; of the last month of YEAR.
        (absolute-from-hebrew
         (list (last-month-of-hebrew-year year) birth-day year))
        ;; Otherwise the normal anniversary, or the corresponding day in
        ;; years that lack the date.
        (absolute-from-hebrew (list birth-month birth-day year)))))

(defun yahrzeit (death-date year)
  "Absolute date of the anniversary of Hebrew DEATH-DATE occurring in Hebrew
YEAR."
  (let ((death-day (extract-day death-date))
        (death-month (extract-month death-date))
        (death-year (extract-year death-date)))
    (cond
      ;; Heshvan 30 depends on the first anniversary; if that was not
      ;; Heshvan 30, use the day before Kislev 1.
      ((and (= death-month 8) (= death-day 30)
            (not (long-heshvan (1+ death-year))))
       (1- (absolute-from-hebrew (list 9 1 year))))
      ;; Kislev 30 likewise; if the first anniversary was not Kislev 30, use
      ;; the day before Teveth 1.
      ((and (= death-month 9) (= death-day 30)
            (short-kislev (1+ death-year)))
       (1- (absolute-from-hebrew (list 10 1 year))))
      ;; Adar II: use the same day of the last month of YEAR.
      ((= death-month 13)
       (absolute-from-hebrew
        (list (last-month-of-hebrew-year year) death-day year)))
      ;; The 30th of Adar I when YEAR is common (so Adar has only 29 days):
      ;; use the last day of Shevat.  Corrected 5/19/93 by EMR.
      ((and (= death-day 30) (= death-month 12) (not (hebrew-leap-year year)))
       (absolute-from-hebrew (list 11 30 year)))
      ;; Otherwise the normal anniversary of the date of death.
      (t (absolute-from-hebrew (list death-month death-day year))))))
