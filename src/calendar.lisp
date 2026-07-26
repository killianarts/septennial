;; The following Lisp code is from ``Calendrical
;; Calculations'' by Nachum Dershowitz and Edward
;; M. Reingold, Software---Practice & Experience, vol. 20,
;; no. 9 (September, 1990), pp. 899--928 and from
;; ``Calendrical Calculations, II: Three Historical
;; Calendars'' by Edward M.  Reingold, Nachum Dershowitz,
;; and Stewart M. Clamen, Software---Practice & Experience,
;; vol. 23, no. 4 (April, 1993), pp. 383--404.

;; This code is in the public domain, but any use of it
;; should publically acknowledge its source.


(defun quotient (m n)
  (floor (/ m n)))

(defun extract-month (date)
  ;; Month field of $date$ = (month day year).
  (first date))

(defun extract-day (date)
  ;; Day field of $date$ = (month day year).
  (second date))

(defun extract-year (date)
  ;; Year field of $date$ = (month day year).
  (third date))

(defmacro sum (expression index initial condition)
  ;; Sum $expression$ for $index$ = $initial$ and successive integers,
  ;; as long as $condition$ holds.
  (let* ((temp (gensym)))
    `(do ((,temp 0 (+ ,temp ,expression))
          (,index ,initial (1+ ,index)))
         ((not ,condition) ,temp))))

(defun last-day-of-gregorian-month (month year)
  ;; Last day in Gregorian $month$ during $year$.
  (if ;; February in a leap year
   (and (= month 2)
        (= (mod year 4) 0)
        (not (member (mod year 400) (list 100 200 300))))
   ;; Then return
   29
   ;; Else return
   (nth (1- month)
        (list 31 28 31 30 31 30 31 31 30 31 30 31))))

(defun absolute-from-gregorian (date)
  ;; Absolute date equivalent to the Gregorian $date$.
  (let* ((month (extract-month date))
         (year (extract-year date)))
    ;;  Return
    (+ (extract-day date)    ;; Days so far this month.
       (sum                  ;; Days in prior months this year.
        (last-day-of-gregorian-month m year) m 1 (< m month))
       (* 365 (1- year))     ;; Days in prior years.
       (quotient (1- year) 4);; Julian leap days in prior years...
       (-                    ;; ...minus prior century years...
        (quotient (1- year) 100))
       (quotient             ;; ...plus prior years divisible...
        (1- year) 400))))    ;; ...by 400.

(defun gregorian-from-absolute (date)
  ;; Gregorian (month day year) corresponding absolute $date$.
  (let* ((approx (quotient date 366));; Approximation from below.
         (year          ;; Search forward from the approximation.
           (+ approx
              (sum 1 y approx
                   (>= date
                       (absolute-from-gregorian
                        (list 1 1 (1+ y)))))))
         (month         ;; Search forward from January.
           (1+ (sum 1 m 1
                    (> date
                       (absolute-from-gregorian
                        (list m
                              (last-day-of-gregorian-month m year)
                              year))))))
         (day           ;; Calculate the day by subtraction.
           (- date (1- (absolute-from-gregorian
                        (list month 1 year))))))
    ;;  Return
    (list month day year)))

(defun Kday-on-or-before (date k)
  ;; Absolute date of the $k$day on or before $date$.
  ;; $k=0$ means Sunday, $k=1$ means Monday, and so on.
  (- date (mod (- date k) 7)))

(defun absolute-from-iso (date)
  ;; Absolute date equivalent to ISO $date$ = (week day year).
  (let* ((week (first date))
         (day (second date))
         (year (third date)))
    ;;  Return
    (+ (Kday-on-or-before
        (absolute-from-gregorian (list 1 4 year))
        1)                       ;;  Days in prior years.
       (* 7 (1- week))           ;;  Days in prior weeks this year.
       (1- day))))               ;;  Prior days this week.

(defun iso-from-absolute (date)
  ;; ISO (week day year) corresponding to the absolute $date$.
  (let* ((approx
           (extract-year (gregorian-from-absolute (- date 3))))
         (year (if (>= date
                       (absolute-from-iso (list 1 1 (1+ approx))))
                   ;; Then
                   (1+ approx)
                   ;; Else
                   approx))
         (week (1+ (quotient
                    (- date (absolute-from-iso (list 1 1 year)))
                    7)))
         (day (if (= 0 (mod date 7))
                  ;; Then
                  7
                  ;; Else
                  (mod date 7))))
    ;;  Return
    (list week day year)))

(defun last-day-of-julian-month (month year)
  ;; Last day in Julian $month$ during $year$.
  (if ;; February in a leap year
   (and (= month 2) (= (mod year 4) 0))
   ;; Then return
   29
   ;; Else return
   (nth (1- month) (list 31 28 31 30 31 30 31 31 30 31 30 31))))

(defun absolute-from-julian (date)
  ;; Absolute date equivalent to Julian $date$.
  (let* ((month (extract-month date))
         (year (extract-year date)))
    ;;  Return
    (+ (extract-day date)    ;; Days so far this month.
       (sum                  ;; Days in prior months this year.
        (last-day-of-julian-month m year) m 1 (< m month))
       (* 365 (1- year))     ;; Days in prior years.
       (quotient (1- year) 4);; Leap days in prior years.
       -2)))                 ;; Days elapsed before absolute date 1.

;; Astro
(defun astro-to-absolute (d)
  "Absolute date of astronomical (Julian) day number D."
  (- d 1721424.5))

(defun astro-from-absolute (d)
  "Astronomical (Julian) day number of absolute date D."
  (+ d 1721424.5))

(defun astro-date-string (&optional date)
  "String of astronomical (Julian) day number after noon UTC of Gregorian DATE.
Defaults to today's date if DATE is not given."
  (number-to-string
   (ceiling
    (astro-from-absolute
     (absolute-from-gregorian (or date (current-date)))))))

(defun hebrew-leap-year (year)
  ;; True if $year$ is a leap year.
  (< (mod (1+ (* 7 year)) 19) 7))

(defun last-month-of-hebrew-year (year)
  ;; Last month of Hebrew $year$.
  (if (hebrew-leap-year year)
      ;; Then return
      13
      ;; Else return
      12))

(defun last-day-of-hebrew-month (month year)
  ;; Last day of $month$ in Hebrew $year$.
  (if (or (member month (list 2 4 6 10 13))
          (and (= month 12) (not (hebrew-leap-year year)))
          (and (= month 8) (not (long-heshvan year)))
          (and (= month 9) (short-kislev year)))
      ;; Then return
      29
      ;; Else return
      30))

(defun hebrew-elapsed-days (year)
  ;; Number of days elapsed from the Sunday prior to the start of the
  ;; Hebrew calendar to the mean conjunction of Tishri of Hebrew $year$.
  (let*
      ((months-elapsed
         (+
          (* 235            ;; Months in complete cycles so far.
             (quotient (1- year) 19))
          (* 12             ;; Regular months in this cycle.
             (mod (1- year) 19))
          (quotient         ;; Leap months this cycle
           (1+ (* 7 (mod (1- year) 19)))
           19)))
       ;;     (parts-elapsed (+ 5604 (* 13753 months-elapsed)))
       ;;     (day                                    ;; Conjunction day
       ;;      (+ 1 (* 29 months-elapsed) (quotient parts-elapsed 25920)))
       ;;     (parts (mod parts-elapsed 25920))       ;; Conjunction parts
       ;;
       ;;  The above lines of code are correct, but can have intermediate
       ;;  values that are too large for a 32-bit machine.  The following
       ;;  lines of code that replace them are equivalent, but avoid the
       ;;  problem.
       ;;
       (parts-elapsed
         (+ 204
            (* 793 (mod months-elapsed 1080))))
       (hours-elapsed
         (+ 5
            (* 12 months-elapsed)
            (* 793 (quotient months-elapsed 1080))
            (quotient parts-elapsed 1080)))
       (day                                    ;; Conjunction day
         (+ 1
            (* 29 months-elapsed)
            (quotient hours-elapsed 24)))
       (parts                                  ;; Conjunction parts
         (+ (* 1080 (mod hours-elapsed 24))
            (mod parts-elapsed 1080)))
       (alternative-day
         (if (or
              (>= parts 19440)  ;; If new moon is at or after midday,
              (and
               (= (mod day 7) 2);; ...or is on a Tuesday...
               (>= parts 9924)  ;; at 9 hours, 204 parts or later...
               (not (hebrew-leap-year year)));; of a common year,
              (and
               (= (mod day 7) 1);; ...or is on a Monday at...
               (>= parts 16789) ;; 15 hours, 589 parts or later...
               (hebrew-leap-year;; at the end of a leap year
                (1- year))))
             ;; Then postpone Rosh HaShanah one day
             (1+ day)
             ;; Else
             day)))
    (if ;; If Rosh HaShanah would occur on Sunday, Wednesday,
     ;; or Friday
     (member (mod alternative-day 7) (list 0 3 5))
     ;; Then postpone it one (more) day and return
     (1+ alternative-day)
     ;; Else return
     alternative-day)))

(defun days-in-hebrew-year (year)
  ;; Number of days in Hebrew $year$.
  (- (hebrew-elapsed-days (1+ year))
     (hebrew-elapsed-days year)))

(defun long-heshvan (year)
  ;; True if Heshvan is long in Hebrew $year$.
  (= (mod (days-in-hebrew-year year) 10) 5))

(defun short-kislev (year)
  ;; True if Kislev is short in Hebrew $year$.
  (= (mod (days-in-hebrew-year year) 10) 3))

(defun absolute-from-hebrew (date)
  ;; Absolute date of Hebrew $date$.
  (let* ((month (extract-month date))
         (day (extract-day date))
         (year (extract-year date)))
    ;; Return
    (+ day                            ;; Days so far this month.
       (if ;; before Tishri
        (< month 7)
        ;; Then add days in prior months this year before and
        ;; after Nisan.
        (+ (sum (last-day-of-hebrew-month m year)
                m 7 (<= m (last-month-of-hebrew-year year)))
           (sum (last-day-of-hebrew-month m year)
                m 1 (< m month)))
        ;; Else add days in prior months this year
        (sum (last-day-of-hebrew-month m year) m 7 (< m month)))
       (hebrew-elapsed-days year);; Days in prior years.
       -1373429)))              ;; Days elapsed before absolute date 1.

(defun hebrew-from-absolute (date)
  ;; Hebrew (month day year) corresponding to absolute $date$.
  (let* ((approx    ;; Approximation from below.
           (quotient (+ date 1373429) 366))
         (year      ;; Search forward from the approximation.
           (+ approx (sum 1 y approx
                          (>= date
                              (absolute-from-hebrew
                               (list 7 1 (1+ y)))))))
         (start      ;; Starting month for search for month.
           (if (< date (absolute-from-hebrew (list 1 1 year)))
               ;; Then start at Tishri
               7
               ;; Else start at Nisan
               1))
         (month      ;; Search forward from either Tishri or Nisan.
           (+ start
              (sum 1 m start
                   (> date
                      (absolute-from-hebrew
                       (list m
                             (last-day-of-hebrew-month m year)
                             year))))))
         (day        ;; Calculate the day by subtraction.
           (- date (1- (absolute-from-hebrew (list month 1 year))))))
    ;; Return
    (list month day year)))

(defun independence-day (year)
  ;; Absolute date of American Independence Day in Gregorian $year$.
  (absolute-from-gregorian (list 7 4 year)))

(defun Nth-Kday (n k month year)
  ;; Absolute date of the $n$th $k$day in Gregorian $month$, $year$.
  ;; If $n$<0, the $n$th $k$day from the end of month is returned
  ;; (that is, -1 is the last $k$day, -2 is the penultimate $k$day,
  ;; and so on).  $k=0$ means Sunday, $k=1$ means Monday, and so on.
  (if (> n 0)
      ;; Then return
      (+ (Kday-on-or-before             ;; First $k$day in month.
          (absolute-from-gregorian
           (list month 7 year)) k)
         (* 7 (1- n)))                  ;; Advance $n-1$ $k$days.
      ;; Else return
      (+ (Kday-on-or-before             ;; Last $k$day in month.
          (absolute-from-gregorian
           (list month
                 (last-day-of-gregorian-month month year)
                 year))
          k)
         (* 7 (1+ n)))))                ;; Go back $-n-1$ $k$days.

(defun labor-day (year)
  ;; Absolute date of American Labor Day in Gregorian $year$.
  (Nth-Kday 1 1 9 year));; First Monday in September.

(defun memorial-day (year)
  ;; Absolute date of American Memorial Day in Gregorian $year$.
  (Nth-Kday -1 1 5 year));; Last Monday in May.

(defun daylight-savings-start (year)
  ;; Absolute date of the start of American daylight savings time
  ;; in Gregorian $year$.
  (Nth-Kday 1 0 4 year));; First Sunday in April.

(defun daylight-savings-end (year)
  ;; Absolute date of the end of American daylight savings time
  ;; in Gregorian $year$.
  (Nth-Kday -1 0 10 year));; Last Sunday in October.

(defun christmas (year)
  ;; Absolute date of Christmas in Gregorian $year$.
  (absolute-from-gregorian (list 12 25 year)))

(defun advent (year)
  ;; Absolute date of Advent in Gregorian $year$.
  (Kday-on-or-before (absolute-from-gregorian (list 12 3 year)) 0))

(defun epiphany (year)
  ;; Absolute date of Epiphany in Gregorian $year$.
  (+ 12 (christmas year)))

(defun eastern-orthodox-christmas (year)
  ;; List of zero or one absolute dates of Eastern Orthodox
  ;; Christmas in Gregorian $year$.
  (let* ((jan1 (absolute-from-gregorian (list 1 1 year)))
         (dec31 (absolute-from-gregorian (list 12 31 year)))
         (y (extract-year (julian-from-absolute jan1)))
         (c1 (absolute-from-julian (list 12 25 y)))
         (c2 (absolute-from-julian (list 12 25 (1+ y)))))
    (append
     (if ;; c1 occurs in current year
      (<= jan1 c1 dec31)
      ;;   Then that date; otherwise, none
      (list c1) nil)
     (if ;; c2 occurs in current year
      (<= jan1 c2 dec31)
      ;;   Then that date; otherwise, none
      (list c2) nil))))

(defun nicaean-rule-easter (year)
  ;; Absolute date of Easter in Julian $year$, according to the rule
  ;; of the Council of Nicaea.
  (let* ((shifted-epact ;; Age of moon for April 5.
           (mod (+ 14
                   (* 11 (mod year 19)))
                30))
         (paschal-moon  ;; Day after full moon on or after March 21.
           (- (absolute-from-julian (list 4 19 year))
              shifted-epact)))
    ;; Return the Sunday following the Paschal moon
    (Kday-on-or-before (+ paschal-moon 7) 0)))

(defun easter (year)
  ;; Absolute date of Easter in Gregorian $year$.
  (let* ((century (1+ (quotient year 100)))
         (shifted-epact        ;; Age of moon for April 5...
           (mod
            (+ 14 (* 11 (mod year 19));;     ...by Nicaean rule
               (-      ;; ...corrected for the Gregorian century rule
                (quotient (* 3 century) 4))
               (quotient;; ...corrected for Metonic cycle inaccuracy.
                (+ 5 (* 8 century)) 25)
               (* 30 century));;              Keeps value positive.
            30))
         (adjusted-epact       ;;  Adjust for 29.5 day month.
           (if (or (= shifted-epact 0)
                   (and (= shifted-epact 1) (< 10 (mod year 19))))
               ;; Then
               (1+ shifted-epact)
               ;; Else
               shifted-epact))
         (paschal-moon;; Day after full moon on or after March 21.
           (- (absolute-from-gregorian (list 4 19 year))
              adjusted-epact)))
    ;; Return the Sunday following the Paschal moon.
    (Kday-on-or-before (+ paschal-moon 7) 0)))

(defun pentecost (year)
  ;; Absolute date of Pentecost in Gregorian $year$.
  (+ 49 (easter year)))

(defun yom-kippur (year)
  ;; Absolute date of Yom Kippur occurring in Gregorian $year$.
  (absolute-from-hebrew (list 7 10 (+ year 3761))))

(defun passover (year)
  ;; Absolute date of Passover occurring in Gregorian $year$.
  (absolute-from-hebrew (list 1 15 (+ year 3760))))

(defun purim (year)
  ;; Absolute date of Purim occurring in Gregorian $year$.
  (absolute-from-hebrew
   (list
    (last-month-of-hebrew-year (+ year 3760));; Adar or Adar II
    14
    (+ year 3760))))

(defun ta-anit-esther (year)
  ;; Absolute date of Ta'anit Esther occurring in Gregorian $year$.
  (let* ((purim-date (purim year)))
    (if ;; Purim is on Sunday
     (= (mod purim-date 7) 0)
     ;; Then return prior Thursday
     (- purim-date 3)
     ;; Else return previous day
     (1- purim-date))))

(defun tisha-b-av (year)
  ;; Absolute date of Tisha B'Av occurring in Gregorian $year$.
  (let* ((ninth-of-av
           (absolute-from-hebrew (list 5 9 (+ year 3760)))))
    (if ;; Ninth of Av is Saturday
     (= (mod ninth-of-av 7) 6)
     ;; Then return the next day
     (1+ ninth-of-av)
     ;; Else return
     ninth-of-av)))

(defun hebrew-birthday (birthdate year)
  ;; Absolute date of the anniversary of Hebrew $birthdate$
  ;; occurring in Hebrew $year$.
  (let* ((birth-day (extract-day birthdate))
         (birth-month (extract-month birthdate))
         (birth-year (extract-year birthdate)))
    (if ;; It's Adar in a normal year or Adar II in a leap year,
     (= birth-month (last-month-of-hebrew-year birth-year))
     ;; Then use the same day in last month of $year$.
     (absolute-from-hebrew
      (list (last-month-of-hebrew-year year) birth-day year))
     ;; Else use the normal anniversary of the birth date,
     ;; or the corresponding day in years without that date
     (absolute-from-hebrew (list birth-month birth-day year)))))

(defun yahrzeit (death-date year)
  ;; Absolute date of the anniversary of Hebrew $death$-$date$
  ;; occurring in Hebrew $year$.
  (let* ((death-day (extract-day death-date))
         (death-month (extract-month death-date))
         (death-year (extract-year death-date)))
    (cond
      ;; If it's Heshvan 30 it depends on the first anniversary; if
      ;; that was not Heshvan 30, use the day before Kislev 1.
      ((and (= death-month 8)
            (= death-day 30)
            (not (long-heshvan (1+ death-year))))
       (1- (absolute-from-hebrew (list 9 1 year))))
      ;; If it's Kislev 30 it depends on the first anniversary; if
      ;; that was not Kislev 30, use the day before Teveth 1.
      ((and (= death-month 9)
            (= death-day 30)
            (short-kislev (1+ death-year)))
       (1- (absolute-from-hebrew (list 10 1 year))))
      ;; If it's Adar II, use the same day in last month of
      ;; year (Adar or Adar II).
      ((= death-month 13)
       (absolute-from-hebrew
        (list (last-month-of-hebrew-year year) death-day year)))
      ;; If it's the 30th in Adar I and $year$ is not a leap year
      ;; (so Adar has only 29 days), use the last day in Shevat.
      ((and (= death-day 30)
            (= death-month 12)
            (not (hebrew-leap-year year)));; Corrected 5/19/93 by EMR
       (absolute-from-hebrew (list 11 30 year)))
      ;; In all other cases, use the normal anniversary of the
      ;; date of death.
      (t (absolute-from-hebrew
          (list death-month death-day year))))))

(defconstant solar-sidereal-year (+ 365 279457/1080000))
(defconstant solar-month (/ solar-sidereal-year 12))
(defconstant lunar-sidereal-month (+ 27 4644439/14438334))
(defconstant lunar-synodic-month (+ 29 7087771/13358334))
(defconstant solar-error 0.5)
(defparameter solar-n-hemi-seasons
  "List of season changes for the northern hemisphere."
  (list "Vernal Equinox" "Summer Solstice" "Autumnal Equinox" "Winter Solstice"))
(defparameter solar-s-hemi-seasons
  "List of season changes for the southern hemisphere."
  (list "Autumnal Equinox" "Winter Solstice" "Vernal Equinox" "Summer Solstice"))
(defvar solar-sidereal-time-greenwich-midnight nil
  "Sidereal time at Greenwich at midnight (Universal Time).")

(defvar solar-northern-spring-or-summer-season nil
  "Non-nil if northern spring or summer and nil otherwise.
Needed for polar areas, in order to know whether the day lasts 0 or 24 hours.")

(defstruct coord
  (latitude nil :type short-float)
  (longitude nil :type short-float))

;; TODO latitude and longitude related stuff

(defconstant float-pi (* 4 (atan 1)) "The value of Pi (3.1415926...).")
(defconstant degrees-to-radians (/ float-pi 180.0)
  "Degrees to radian conversion constant.")
(defconstant radians-to-degrees (/ 180.0 float-pi)
  "Radian to degree conversion constant.")

(defmacro degrees-to-radians (x)
  "Convert X from degrees to radians."
  (list '* degrees-to-radians x))
(defmacro radians-to-degrees (x)
  "Convert X from radians to degrees."
  (list '* radians-to-degrees x))

(defun solar-sin-degrees (x)
  "Return sin of X degrees."
  (sin (degrees-to-radians (mod x 360.0))))

(defun solar-cosine-degrees (x)
  "Return cosine of X degrees."
  (cos (degrees-to-radians (mod x 360.0))))

(defun solar-tangent-degrees (x)
  "Return tangent of X degrees."
  (tan (degrees-to-radians (mod x 360.0))))

(defun solar-xy-to-quadrant (x y)
  "Determine the quadrant of the point X, Y."
  (if (> x 0)
      (if (> y 0) 1 4)
      (if (> y 0) 2 3)))

(defun solar-degrees-to-quadrant (angle)
  "Determine the quadrant of ANGLE degrees."
  (1+ (floor (mod angle 360) 90)))

(defun solar-arctan (x quad)
  "Arctangent of X in quadrant QUAD."
  (let ((deg (radians-to-degrees (atan x))))
    (cond ((= quad 2) (+ deg 180))
          ((= quad 3) (+ deg 180))
          ((= quad 4) (+ deg 360))
          (t          deg))))

(defun solar-atn2 (x y)
  "Arctangent of point X, Y."
  (if (zerop x)
      (if (> y 0) 90 270)
      (solar-arctan (/ y x) (solar-xy-to-quadrant x y))))

(defun solar-arccos (x)
  "Arccosine of X."
  (let ((y (sqrt (- 1 (* x x)))))
    (solar-atn2 x y)))

(defun solar-arcsin (y)
  "Arcsin of Y."
  (let ((x (sqrt (- 1 (* y y)))))
    (solar-atn2 x y)))

(defun solar-degrees-to-hours (degrees)
  "Convert DEGREES to hours."
  (/ degrees 15.0))

(defun solar-hours-to-days (hour)
  "Convert HOUR to decimal fraction of a day."
  (/ hour 24.0))

(defun solar-right-ascension (longitude obliquity)
  "Right ascension of the sun, in hours, given LONGITUDE and OBLIQUITY.
Both arguments are in degrees."
  (solar-degrees-to-hours
   (solar-arctan
    (* (solar-cosine-degrees obliquity) (solar-tangent-degrees longitude))
    (solar-degrees-to-quadrant longitude))))

(defun solar-declination (longitude obliquity)
  "Declination of the sun, in degrees, given LONGITUDE and OBLIQUITY.
Both arguments are in degrees."
  (solar-arcsin
   (* (solar-sin-degrees obliquity)
      (solar-sin-degrees longitude))))

(defun solar-ecliptic-coordinates (time sunrise-flag)
  "Return solar longitude, ecliptic inclination, equation of time, nutation.
Values are for TIME in Julian centuries of Ephemeris Time since
January 1st, 2000, at 12 ET.  Longitude and inclination are in
degrees, equation of time in hours, and nutation in seconds of longitude.
If SUNRISE-FLAG is non-nil, only calculate longitude and inclination."
  (let* ((l (+ 280.46645
               (* 36000.76983 time)
               (* 0.0003032 time time))) ; sun mean longitude
         (ml (+ 218.3165
                (* 481267.8813 time)))  ; moon mean longitude
         (m (+ 357.52910
               (* 35999.05030 time)
               (* -0.0001559 time time)
               (* -0.00000048 time time time))) ; sun mean anomaly
         (i (+ 23.43929111 (* -0.013004167 time)
               (* -0.00000016389 time time)
               (* 0.0000005036 time time time))) ; mean inclination
         (c (+ (* (+ 1.914600
                     (* -0.004817 time)
                     (* -0.000014 time time))
                  (solar-sin-degrees m))
               (* (+ 0.019993 (* -0.000101 time))
                  (solar-sin-degrees (* 2 m)))
               (* 0.000290
                  (solar-sin-degrees (* 3 m))))) ; center equation
         (L (+ l c))                             ; total longitude
         ;; Longitude of moon's ascending node on the ecliptic.
         (omega (+ 125.04
                   (* -1934.136 time)))
         ;; nut = nutation in longitude, measured in seconds of angle.
         (nut (unless sunrise-flag
                (+ (* -17.20 (solar-sin-degrees omega))
                   (* -1.32 (solar-sin-degrees (* 2 l)))
                   (* -0.23 (solar-sin-degrees (* 2 ml)))
                   (* 0.21 (solar-sin-degrees (* 2 omega))))))
         (ecc (unless sunrise-flag     ; eccentricity of earth's orbit
                (+ 0.016708617
                   (* -0.000042037 time)
                   (* -0.0000001236 time time))))
         (app (+ L                      ; apparent longitude of sun
                 -0.00569
                 (* -0.00478
                    (solar-sin-degrees omega))))
         (y (unless sunrise-flag
              (* (solar-tangent-degrees (/ i 2))
                 (solar-tangent-degrees (/ i 2)))))
         ;; Equation of time, in hours.
         (time-eq (unless sunrise-flag
                    (/ (* 12 (+ (* y (solar-sin-degrees (* 2 l)))
                                (* -2 ecc (solar-sin-degrees m))
                                (* 4 ecc y (solar-sin-degrees m)
                                   (solar-cosine-degrees (* 2 l)))
                                (* -0.5 y y  (solar-sin-degrees (* 4 l)))
                                (* -1.25 ecc ecc (solar-sin-degrees (* 2 m)))))
                       float-pi))))
    (list app i time-eq nut)))

(defun solar-ephemeris-correction (year)
  "Ephemeris time minus Universal Time during Gregorian YEAR.
Result is in days.  For the years 1800-1987, the maximum error is
1.9 seconds.  For the other years, the maximum error is about 30 seconds."
  (cond ((and (<= 1988 year) (< year 2020))
         (/ (+ year -2000 67.0) 60.0 60.0 24.0))
        ((and (<= 1900 year) (< year 1988))
         (let* ((theta (/ (- (astro-from-absolute
                              (absolute-from-gregorian
                               (list 7 1 year)))
                             (astro-from-absolute
                              (absolute-from-gregorian
                               '(1 1 1900))))
                          36525.0))
                (theta2 (* theta theta))
                (theta3 (* theta2 theta))
                (theta4 (* theta2 theta2))
                (theta5 (* theta3 theta2)))
           (+ -0.00002
              (* 0.000297 theta)
              (* 0.025184 theta2)
              (* -0.181133 theta3)
              (* 0.553040 theta4)
              (* -0.861938 theta5)
              (* 0.677066 theta3 theta3)
              (* -0.212591 theta4 theta3))))
        ((and (<= 1800 year) (< year 1900))
         (let* ((theta (/ (- (astro-from-absolute
                              (absolute-from-gregorian
                               (list 7 1 year)))
                             (astro-from-absolute
                              (absolute-from-gregorian
                               '(1 1 1900))))
                          36525.0))
                (theta2 (* theta theta))
                (theta3 (* theta2 theta))
                (theta4 (* theta2 theta2))
                (theta5 (* theta3 theta2)))
           (+ -0.000009
              (* 0.003844 theta)
              (* 0.083563 theta2)
              (* 0.865736 theta3)
              (* 4.867575 theta4)
              (* 15.845535 theta5)
              (* 31.332267 theta3 theta3)
              (* 38.291999 theta4 theta3)
              (* 28.316289 theta4 theta4)
              (* 11.636204 theta4 theta5)
              (* 2.043794 theta5 theta5))))
        ((and (<= 1620 year) (< year 1800))
         (let ((x (/ (- year 1600) 10.0)))
           (/ (+ (* 2.19167 x x) (* -40.675 x) 196.58333) 60.0 60.0 24.0)))
        (t (let* ((tmp (- (astro-from-absolute
                           (absolute-from-gregorian
                            (list 1 1 year)))
                          2382148))
                  (second (- (/ (* tmp tmp) 41048480.0) 15)))
             (/ second 60.0 60.0 24.0)))))

(defun solar-ephemeris-time (time)
  "Ephemeris Time at moment TIME.
TIME is a pair with the first component being the number of Julian centuries
elapsed at 0 Universal Time, and the second component counting Universal Time
hours.  For instance, the pair corresponding to November 28, 1995 at 16 UT is
\(-0.040945 16), -0.040945 being the number of Julian centuries elapsed between
Jan 1, 2000 at 12 UT and November 28, 1995 at 0 UT.

Result is in Julian centuries of ephemeris time."
  (let* ((t0 (car time))
         (ut (cadr time))
         (t1 (+ t0 (/ (/ ut 24.0) 36525)))
         (y (+ 2000 (* 100 t1)))
         (dt (* 86400 (solar-ephemeris-correction (floor y)))))
    (+ t1 (/ (/ dt 86400) 36525))))

(defun solar-equatorial-coordinates (time sunrise-flag)
  "Right ascension (in hours) and declination (in degrees) of the sun at TIME.
TIME is a pair with the first component being the number of
Julian centuries elapsed at 0 Universal Time, and the second
component counting Universal Time hours.  For instance, the pair
corresponding to November 28, 1995 at 16 UT is (-0.040945 16),
-0.040945 being the number of Julian centuries elapsed between
Jan 1, 2000 at 12 UT and November 28, 1995 at 0 UT.  SUNRISE-FLAG is passed
to `solar-ecliptic-coordinates'."
  (let ((ec (solar-ecliptic-coordinates (solar-ephemeris-time time)
                                        sunrise-flag)))
    (list (solar-right-ascension (car ec) (cadr ec))
          (solar-declination (car ec) (cadr ec)))))

(defun solar-horizontal-coordinates (time latitude longitude sunrise-flag)
  "Azimuth and height of the sun at TIME, LATITUDE, and LONGITUDE.
TIME is a pair with the first component being the number of
Julian centuries elapsed at 0 Universal Time, and the second
component counting Universal Time hours.  For instance, the pair
corresponding to November 28, 1995 at 16 UT is (-0.040945 16),
-0.040945 being the number of Julian centuries elapsed between
Jan 1, 2000 at 12 UT and November 28, 1995 at 0 UT.  SUNRISE-FLAG
is passed to `solar-ecliptic-coordinates'.  Azimuth and
height (between -180 and 180) are both in degrees."
  (let* ((ut (cadr time))
         (ec (solar-equatorial-coordinates time sunrise-flag))
         (st (+ solar-sidereal-time-greenwich-midnight
                (* ut 1.00273790935)))
         ;; Hour angle (in degrees).
         (ah (- (* st 15) (* 15 (car ec)) (* -1 longitude)))
         (de (cadr ec))
         (azimuth (solar-atn2 (- (* (solar-cosine-degrees ah)
                                    (solar-sin-degrees latitude))
                                 (* (solar-tangent-degrees de)
                                    (solar-cosine-degrees latitude)))
                              (solar-sin-degrees ah)))
         (height (solar-arcsin
                  (+ (* (solar-sin-degrees latitude) (solar-sin-degrees de))
                     (* (solar-cosine-degrees latitude)
                        (solar-cosine-degrees de)
                        (solar-cosine-degrees ah))))))
    (if (> height 180) (setq height (- height 360)))
    (list azimuth height)))

(defun solar-moment (direction latitude longitude time height)
  "Sunrise/sunset at location.
Sunrise if DIRECTION =-1 or sunset if =1 at LATITUDE, LONGITUDE, with midday
being TIME.

TIME is a pair with the first component being the number of Julian centuries
elapsed at 0 Universal Time, and the second component counting Universal Time
hours.  For instance, the pair corresponding to November 28, 1995 at 16 UT is
\(-0.040945 16), -0.040945 being the number of Julian centuries elapsed between
Jan 1, 2000 at 12 UT and November 28, 1995 at 0 UT.

HEIGHT is the angle the center of the sun has over the horizon for the contact
we are trying to find.  For sunrise and sunset, it is usually -0.61 degrees,
accounting for the edge of the sun being on the horizon.

Uses binary search."
  (let* ((ut (cadr time))
         (possible t)        ; we assume that rise or set are possible
         (utmin (+ ut (* direction 12.0)))
         (utmax ut)     ; the time searched is between utmin and utmax
         ;; utmin and utmax are in hours.
         (utmoment-old utmin)           ; rise or set approximation
         (utmoment utmax)               ; rise or set approximation
         (hut 0)                        ; sun height at utmoment
         (t0 (car time))
         (hmin (cadr (solar-horizontal-coordinates (list t0 utmin)
                                                   latitude longitude t)))
         (hmax (cadr (solar-horizontal-coordinates (list t0 utmax)
                                                   latitude longitude t))))
    ;; -0.61 degrees is the height of the middle of the sun, when it
    ;; rises or sets.
    (if (< hmin height)
        (if (> hmax height)
            (while ;;; (< i 20)   ; we perform a simple dichotomy
;;; (> (abs (- hut height)) epsilon)
             (>= (abs (- utmoment utmoment-old))
                 (/ solar-error 60))
             (setq utmoment-old utmoment
                   utmoment (/ (+ utmin utmax) 2)
                   hut (cadr (solar-horizontal-coordinates
                              (list t0 utmoment) latitude longitude t)))
             (if (< hut height) (setq utmin utmoment))
             (if (> hut height) (setq utmax utmoment)))
            (setq possible nil))          ; the sun never rises
        (setq possible nil))              ; the sun never sets
    (if possible utmoment)))

(defun solar-sunrise-and-sunset (time latitude longitude height)
  "Sunrise, sunset and length of day.
Parameters are the midday TIME and the LATITUDE, LONGITUDE of the location.

TIME is a pair with the first component being the number of Julian centuries
elapsed at 0 Universal Time, and the second component counting Universal Time
hours.  For instance, the pair corresponding to November 28, 1995 at 16 UT is
\(-0.040945 16), -0.040945 being the number of Julian centuries elapsed between
Jan 1, 2000 at 12 UT and November 28, 1995 at 0 UT.

HEIGHT is the angle the center of the sun has over the horizon for the contact
we are trying to find.  For sunrise and sunset, it is usually -0.61 degrees,
accounting for the edge of the sun being on the horizon.

Coordinates are included because this function is called with latitude=1
degrees to find out if polar regions have 24 hours of sun or only night."
  (let ((rise-time (solar-moment -1 latitude longitude time height))
        (set-time (solar-moment 1 latitude longitude time height))
        day-length)
    (if (not (and rise-time set-time))
        (if (or (and (> latitude 0)
                     solar-northern-spring-or-summer-season)
                (and (< latitude 0)
                     (not solar-northern-spring-or-summer-season)))
            (setq day-length 24)
            (setq day-length 0))
        (setq day-length (- set-time rise-time)))
    (list (if rise-time (+ rise-time (/ *time-zone* 60.0)) nil)
          (if set-time (+ set-time (/ *time-zone* 60.0)) nil)
          day-length)))

(defun solar-longitude (d)
  "Longitude of sun on astronomical (Julian) day number D.
Accuracy is about 0.0006 degree (about 365.25*24*60*0.0006/360 = 1 minutes).
The values of `daylight-savings-starts',
`daylight-savings-starts-time', `daylight-savings-ends',
`daylight-savings-ends-time', `daylight-time-offset', and
`*time-zone*' are used to interpret local time."
  (let* ((a-d (astro-to-absolute d))
         ;; Get Universal Time.
         (date (astro-from-absolute
                (- a-d
                   (if (dst-in-effect a-d)
                       (/ daylight-time-offset 24.0 60.0) 0)
                   (/ *time-zone* 60.0 24.0))))
         ;; Get Ephemeris Time.
         (date (+ date (solar-ephemeris-correction
                        (extract-year
                         (gregorian-from-absolute
                          (floor
                           (astro-to-absolute
                            date)))))))
         (U (/ (- date 2451545) 3652500))
         (longitude
           (+ 4.9353929
              (* 62833.1961680 U)
              (* 0.0000001
                 (apply #'+
                        (mapcar (lambda (x)
                                  (* (car x)
                                     (sin (mod
                                           (+ (cadr x)
                                              (* (nth 2 x) U))
                                           (* 2 float-pi)))))
                                solar-data-list)))))
         (aberration
           (* 0.0000001 (- (* 17 (cos (+ 3.10 (* 62830.14 U)))) 973)))
         (A1 (mod (+ 2.18 (* U (+ -3375.70 (* 0.36 U)))) (* 2 float-pi)))
         (A2 (mod (+ 3.51 (* U (+ 125666.39 (* 0.10 U)))) (* 2 float-pi)))
         (nutation (* -0.0000001 (+ (* 834 (sin A1)) (* 64 (sin A2))))))
    (mod (radians-to-degrees (+ longitude aberration nutation)) 360.0)))

(defun zodiac (days)
  ;; Zodiacal sign of the sun, as integer in range 1..12,
  ;; for date and fraction of day $days$.
  (1+ (quotient (solar-longitude days) 30)))

(defun lunar-longitude (days)
  ;; Mean sidereal longitude of the moon, in degrees,
  ;; at date and fraction of day $days$.
  (* (mod (/ days lunar-sidereal-month) 1) 360))

(defun lunar-phase (days)
  ;; Longitudinal distance between the sun and the moon, as an integer
  ;; in the range 1..30, at date and fraction of day $days$.
  (1+ (quotient
       (mod (- (lunar-longitude days) (solar-longitude days))
            360)
       12)))

(defun new-moon (days)
  ;; Time of the most recent mean conjunction at or before
  ;; date and fraction of day $days$.
  (- days (mod days lunar-synodic-month)))
