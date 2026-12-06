;;;; solar.lisp --- Sunrise, sunset and candle lighting.
;;;;
;;;; The solar-position formulae are a Common Lisp port of GNU Emacs's
;;;; solar.el (Edward M. Reingold and Denis B. Roegel), which follows
;;;; the Nautical Almanac Office's *Almanac for Computers 1984* and
;;;; Meeus, *Astronomical Algorithms*.  Sunrise and sunset are
;;;; specified accurate to the minute for 1951--2050.
;;;;
;;;; solar.el is part of GNU Emacs and is licensed under the GNU GPL
;;;; version 3 or later.  This port is therefore under the same
;;;; license.  The rest of the CALENDAR system (the Dershowitz and
;;;; Reingold calendars) remains public domain.
;;;;
;;;; The search itself returns Universal Time.  Civil local time, including
;;;; daylight saving, is applied afterwards from an IANA timezone via
;;;; almighty-toki (nicknamed AT here), which reads the zone files' POSIX
;;;; footer rule past their last transition and local mean time before
;;;; their first.  Longitude is not a timezone.
;;;;
;;;; DATE arguments are Gregorian (month day year), like the rest of
;;;; this system.  LATITUDE is signed degrees, north positive;
;;;; LONGITUDE is signed degrees, east positive.

(uiop:define-package #:calendar/solar
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian
                #:gregorian-from-absolute)
  (:local-nicknames (#:at #:almighty-toki))
  (:export #:*solar-error*
           #:*sunset-depression*
           #:*default-candle-minutes*
           #:location
           #:make-location
           #:location-p
           #:copy-location
           #:location-latitude
           #:location-longitude
           #:location-timezone
           #:location-name
           #:sunrise-sunset-ut
           #:sunrise
           #:sunset
           #:sunrise-sunset
           #:sunrise-at
           #:sunset-at
           #:sunrise-sunset-at
           #:candle-lighting
           #:candle-lighting-at
           #:*havdalah-opinions*
           #:*default-havdalah-opinion*
           #:havdalah-opinion
           #:havdalah
           #:havdalah-at))

(in-package #:calendar/solar)

(defparameter *solar-error* 0.5d0
  "Tolerance in minutes for the sunrise/sunset binary search.
The default of half a minute makes the result correct to the displayed
minute.  It is useless to go below about 0.04 minutes: the solar
longitude used here is only good to 0.01 degrees.")

(defparameter *sunset-depression* -0.61d0
  "Solar altitude in degrees at sunrise/sunset.

-0.61 is the USNO 1984 / Emacs calendar value: the sun's center when
its upper limb is on the horizon, with a simplified refraction term.
NOAA and hebcal use -0.833 (34' refraction plus 16' semi-diameter).
Pass :DEPRESSION -0.833d0 to match those.")

(defparameter *default-candle-minutes* 18
  "Minutes before sunset for candle lighting.  18 is the common
Ashkenazi figure; Jerusalem is often 40.")

(defparameter *havdalah-opinions*
  '((:geonim       :depression -7.083d0)
    (:standard     :depression -8.5d0)
    (:fixed-42     :minutes 42)
    (:fixed-50     :minutes 50)
    (:rabbeinu-tam :minutes 72))
  "Customary reckonings of tzeit hakochavim, as an alist of
OPINION -> (:DEPRESSION degrees) or (:MINUTES after-sunset).

A degree opinion is a solar depression, so it lengthens with latitude
and season; a minute opinion is a flat offset from sunset at
*SUNSET-DEPRESSION* and does not.

  :geonim        7.083 degrees, three medium stars, ~3 mil after shkiah
  :standard      8.5 degrees, the common North American figure
  :fixed-42      42 minutes after sunset
  :fixed-50      50 minutes after sunset
  :rabbeinu-tam  72 minutes after sunset, the stringent reckoning")

(defparameter *default-havdalah-opinion* :standard
  "Opinion used by HAVDALAH when none is given.")

(defstruct (location (:constructor %make-location)
                     (:conc-name location-))
  "An observer: signed LATITUDE (north +) and LONGITUDE (east +) in
degrees, an IANA TIMEZONE name or almighty-toki timezone object, and an
optional NAME."
  latitude
  longitude
  timezone
  name)

(defun make-location (&key latitude longitude timezone name)
  (%make-location :latitude (and latitude (as-double latitude))
                  :longitude (and longitude (as-double longitude))
                  :timezone timezone
                  :name name))

(declaim (inline as-double))
(defun as-double (x)
  (coerce x 'double-float))

(defconstant +pi+ (* 4d0 (atan 1d0)))
(defconstant +degrees-to-radians+ (/ +pi+ 180d0))
(defconstant +radians-to-degrees+ (/ 180d0 +pi+))
(defconstant +j2000-jd+ 2451545d0
  "Julian day of 2000-01-01 12:00 TT.")
(defconstant +absolute-to-jd+ 1721424.5d0
  "Julian day of absolute date 0 (noon-based: absolute 1 is JD 1721425.5).")

(defun julian-day-from-absolute (absolute)
  "Julian day number at noon UT of absolute date ABSOLUTE."
  (+ absolute +absolute-to-jd+))

(defun degrees-to-radians (degrees)
  (* degrees +degrees-to-radians+))

(defun radians-to-degrees (radians)
  (* radians +radians-to-degrees+))

(defun solar-sin-degrees (x)
  (sin (degrees-to-radians (mod (as-double x) 360d0))))

(defun solar-cosine-degrees (x)
  (cos (degrees-to-radians (mod (as-double x) 360d0))))

(defun solar-tangent-degrees (x)
  (tan (degrees-to-radians (mod (as-double x) 360d0))))

(defun solar-xy-to-quadrant (x y)
  (if (plusp x)
      (if (plusp y) 1 4)
      (if (plusp y) 2 3)))

(defun solar-degrees-to-quadrant (angle)
  (1+ (floor (mod angle 360d0) 90d0)))

(defun solar-arctan (x quad)
  "Arctangent of X (a slope) in quadrant QUAD, in degrees."
  (let ((deg (radians-to-degrees (atan x))))
    (cond ((or (= quad 2) (= quad 3)) (+ deg 180d0))
          ((= quad 4) (+ deg 360d0))
          (t deg))))

(defun solar-atn2 (x y)
  "Angle in degrees of the point (X, Y).  X is the cosine-like coordinate."
  (if (zerop x)
      (if (plusp y) 90d0 270d0)
      (solar-arctan (/ y x) (solar-xy-to-quadrant x y))))

(defun clip-unit (x)
  (cond ((> x 1d0) 1d0)
        ((< x -1d0) -1d0)
        (t x)))

(defun solar-arccos (x)
  (let ((x (clip-unit (as-double x))))
    (solar-atn2 x (sqrt (- 1d0 (* x x))))))

(defun solar-arcsin (y)
  (let ((y (clip-unit (as-double y))))
    (solar-atn2 (sqrt (- 1d0 (* y y))) y)))

(defun solar-right-ascension (ecliptic-longitude obliquity)
  "Right ascension of the sun in hours, given ecliptic LONGITUDE and
OBLIQUITY in degrees."
  (/ (solar-arctan
      (* (solar-cosine-degrees obliquity)
         (solar-tangent-degrees ecliptic-longitude))
      (solar-degrees-to-quadrant ecliptic-longitude))
     15d0))

(defun solar-declination (ecliptic-longitude obliquity)
  "Declination of the sun in degrees."
  (solar-arcsin
   (* (solar-sin-degrees obliquity)
      (solar-sin-degrees ecliptic-longitude))))

;;; Apparent longitude, mean obliquity, equation of time (hours) and
;;; nutation (arcseconds) at TIME Julian centuries of ephemeris time
;;; since J2000.  When SUNRISE-P is true, only longitude and obliquity
;;; are computed; the last two values are NIL.

(defun solar-ecliptic-coordinates (time &optional sunrise-p)
  (let* ((time (as-double time))
         (l (+ 280.46645d0
               (* 36000.76983d0 time)
               (* 0.0003032d0 time time)))
         (ml (+ 218.3165d0 (* 481267.8813d0 time)))
         (m (+ 357.52910d0
               (* 35999.05030d0 time)
               (* -0.0001559d0 time time)
               (* -0.00000048d0 time time time)))
         (i (+ 23.43929111d0
               (* -0.013004167d0 time)
               (* -0.00000016389d0 time time)
               (* 0.0000005036d0 time time time)))
         (c (+ (* (+ 1.914600d0
                     (* -0.004817d0 time)
                     (* -0.000014d0 time time))
                  (solar-sin-degrees m))
               (* (+ 0.019993d0 (* -0.000101d0 time))
                  (solar-sin-degrees (* 2d0 m)))
               (* 0.000290d0 (solar-sin-degrees (* 3d0 m)))))
         (total-longitude (+ l c))
         (omega (+ 125.04d0 (* -1934.136d0 time)))
         (app (+ total-longitude
                 -0.00569d0
                 (* -0.00478d0 (solar-sin-degrees omega)))))
    (if sunrise-p
        (list app i nil nil)
        (let* ((nut (+ (* -17.20d0 (solar-sin-degrees omega))
                       (* -1.32d0 (solar-sin-degrees (* 2d0 l)))
                       (* -0.23d0 (solar-sin-degrees (* 2d0 ml)))
                       (* 0.21d0 (solar-sin-degrees (* 2d0 omega)))))
               (ecc (+ 0.016708617d0
                       (* -0.000042037d0 time)
                       (* -0.0000001236d0 time time)))
               (y (let ((ti (solar-tangent-degrees (/ i 2d0))))
                    (* ti ti)))
               (time-eq (/ (* 12d0
                              (+ (* y (solar-sin-degrees (* 2d0 l)))
                                 (* -2d0 ecc (solar-sin-degrees m))
                                 (* 4d0 ecc y (solar-sin-degrees m)
                                    (solar-cosine-degrees (* 2d0 l)))
                                 (* -0.5d0 y y (solar-sin-degrees (* 4d0 l)))
                                 (* -1.25d0 ecc ecc
                                    (solar-sin-degrees (* 2d0 m)))))
                           +pi+)))
          (list app i time-eq nut)))))

;;; ΔT = ET − UT, in days.  The 1988–2020 linear piece in solar.el
;;; stopped at 2020 and dropped into a historical polynomial (~1 minute
;;; off today).  The same linear piece is used through 2050; outside
;;; 1620–2050 the error can be tens of seconds, still inside the
;;; stated minute-level accuracy.

(defun solar-ephemeris-correction (year)
  (cond ((and (<= 1988 year) (<= year 2050))
         (/ (+ year -2000 67d0) 86400d0))
        ((and (<= 1900 year) (< year 1988))
         (let* ((theta (/ (- (julian-day-from-absolute
                              (absolute-from-gregorian (list 7 1 year)))
                             (julian-day-from-absolute
                              (absolute-from-gregorian '(1 1 1900))))
                          36525d0))
                (theta2 (* theta theta))
                (theta3 (* theta2 theta))
                (theta4 (* theta2 theta2))
                (theta5 (* theta3 theta2)))
           (+ -0.00002d0
              (* 0.000297d0 theta)
              (* 0.025184d0 theta2)
              (* -0.181133d0 theta3)
              (* 0.553040d0 theta4)
              (* -0.861938d0 theta5)
              (* 0.677066d0 theta3 theta3)
              (* -0.212591d0 theta4 theta3))))
        ((and (<= 1800 year) (< year 1900))
         (let* ((theta (/ (- (julian-day-from-absolute
                              (absolute-from-gregorian (list 7 1 year)))
                             (julian-day-from-absolute
                              (absolute-from-gregorian '(1 1 1900))))
                          36525d0))
                (theta2 (* theta theta))
                (theta3 (* theta2 theta))
                (theta4 (* theta2 theta2))
                (theta5 (* theta3 theta2)))
           (+ -0.000009d0
              (* 0.003844d0 theta)
              (* 0.083563d0 theta2)
              (* 0.865736d0 theta3)
              (* 4.867575d0 theta4)
              (* 15.845535d0 theta5)
              (* 31.332267d0 theta3 theta3)
              (* 38.291999d0 theta4 theta3)
              (* 28.316289d0 theta4 theta4)
              (* 11.636204d0 theta4 theta5)
              (* 2.043794d0 theta5 theta5))))
        ((and (<= 1620 year) (< year 1800))
         (let ((x (/ (- year 1600) 10d0)))
           (/ (+ (* 2.19167d0 x x) (* -40.675d0 x) 196.58333d0) 86400d0)))
        (t
         (let* ((tmp (- (julian-day-from-absolute
                         (absolute-from-gregorian (list 1 1 year)))
                        2382148d0))
                (second (- (/ (* tmp tmp) 41048480d0) 15d0)))
           (/ second 86400d0)))))

;;; TIME is (t0 ut-hours): T0 = Julian centuries at 0h UT, UT-HOURS
;;; the time of day.  Result is Julian centuries of ephemeris time.

(defun solar-ephemeris-time (time)
  (let* ((t0 (as-double (first time)))
         (ut (as-double (second time)))
         (t1 (+ t0 (/ (/ ut 24d0) 36525d0)))
         (year (+ 2000d0 (* 100d0 t1)))
         (dt (* 86400d0 (solar-ephemeris-correction (floor year)))))
    (+ t1 (/ (/ dt 86400d0) 36525d0))))

(defun solar-equatorial-coordinates (time &optional sunrise-p)
  (let ((ec (solar-ecliptic-coordinates (solar-ephemeris-time time) sunrise-p)))
    (list (solar-right-ascension (first ec) (second ec))
          (solar-declination (first ec) (second ec)))))

(defun solar-horizontal-coordinates (time latitude longitude sidereal
                                     &optional sunrise-p)
  "Azimuth and altitude of the sun in degrees at TIME, LATITUDE, LONGITUDE.
SIDEREAL is Greenwich sidereal time in hours at 0h UT of TIME's date."
  (let* ((ut (as-double (second time)))
         (ec (solar-equatorial-coordinates time sunrise-p))
         (st (+ sidereal (* ut 1.00273790935d0)))
         (ah (- (* st 15d0) (* 15d0 (first ec)) (- longitude)))
         (de (second ec))
         (azimuth (solar-atn2 (- (* (solar-cosine-degrees ah)
                                    (solar-sin-degrees latitude))
                                 (* (solar-tangent-degrees de)
                                    (solar-cosine-degrees latitude)))
                              (solar-sin-degrees ah)))
         (height (solar-arcsin
                  (+ (* (solar-sin-degrees latitude)
                        (solar-sin-degrees de))
                     (* (solar-cosine-degrees latitude)
                        (solar-cosine-degrees de)
                        (solar-cosine-degrees ah))))))
    (when (> height 180d0)
      (decf height 360d0))
    (list azimuth height)))

(defun solar-altitude (t0 ut latitude longitude sidereal sunrise-p)
  (second (solar-horizontal-coordinates (list t0 ut) latitude longitude
                                        sidereal sunrise-p)))

;;; Binary search for the UT hour when the sun's altitude crosses HEIGHT.
;;; DIRECTION is -1 for sunrise (search the 12h before midday) or +1 for
;;; sunset.  Returns NIL if the sun does not cross HEIGHT in that window.

(defun solar-moment (direction latitude longitude time height sidereal)
  (let* ((ut (as-double (second time)))
         (t0 (as-double (first time)))
         (utmin (+ ut (* direction 12d0)))
         (utmax ut)
         (hmin (solar-altitude t0 utmin latitude longitude sidereal t))
         (hmax (solar-altitude t0 utmax latitude longitude sidereal t)))
    (when (and (< hmin height) (> hmax height))
      (let ((utmoment-old utmin)
            (utmoment utmax)
            (lo utmin)
            (hi utmax))
        (loop while (>= (abs (- utmoment utmoment-old))
                        (/ *solar-error* 60d0))
              do (setf utmoment-old utmoment
                       utmoment (/ (+ lo hi) 2d0))
                 (let ((hut (solar-altitude t0 utmoment latitude longitude
                                            sidereal t)))
                   (when (< hut height) (setf lo utmoment))
                   (when (> hut height) (setf hi utmoment))))
        utmoment))))

(defun solar-julian-ut-centuries (date)
  "Julian centuries since 2000-01-01 12:00 UT for Gregorian DATE.
DATE may have a fractional day."
  (/ (- (absolute-from-gregorian date)
        (absolute-from-gregorian (list 1 1.5d0 2000)))
     36525d0))

(defun solar-time-equation (date ut)
  "Equation of time in hours at Gregorian DATE, Universal Time UT hours."
  (third (solar-ecliptic-coordinates
          (solar-ephemeris-time (list (solar-julian-ut-centuries date) ut))
          nil)))

(defun solar-exact-local-noon (date longitude)
  "Gregorian date and UT hours of local noon on local DATE at LONGITUDE.
The returned date can differ from DATE near the date line."
  (let* ((ut (- 12d0 (/ (as-double longitude) 15d0)))
         (ut (- ut (solar-time-equation date ut)))
         (nd date))
    (cond ((>= ut 24d0)
           (setf nd (gregorian-from-absolute
                     (1+ (absolute-from-gregorian
                          (list (extract-month date)
                                (truncate (extract-day date))
                                (extract-year date)))))
                 ut (- ut 24d0)))
          ((< ut 0d0)
           (setf nd (gregorian-from-absolute
                     (1- (absolute-from-gregorian
                          (list (extract-month date)
                                (truncate (extract-day date))
                                (extract-year date)))))
                 ut (+ ut 24d0)))
          (t
           (setf nd (gregorian-from-absolute
                     (absolute-from-gregorian
                      (list (extract-month date)
                            (truncate (extract-day date))
                            (extract-year date)))))))
    (list nd ut)))

(defun solar-sidereal-time (t0)
  "Greenwich apparent sidereal time in hours at 0h UT of T0 (Julian centuries)."
  (let* ((t0 (as-double t0))
         (mean-sid (+ 6.6973746d0
                      (* 2400.051337d0 t0)
                      (* 0.0000258622d0 t0 t0)
                      (* -0.0000000017222d0 t0 t0 t0)))
         (nut-i (solar-ecliptic-coordinates
                 (solar-ephemeris-time (list t0 0d0))
                 nil))
         (nut (fourth nut-i))
         (i (second nut-i)))
    (mod (+ (mod (+ mean-sid
                    (/ (* nut (solar-cosine-degrees i)) 15d0 3600d0))
                 24d0)
            24d0)
         24d0)))

(defun sunrise-sunset-ut (date latitude longitude
                          &key (depression *sunset-depression*))
  "Universal Time of sunrise and sunset on Gregorian DATE at LATITUDE,
LONGITUDE.  Returns (VALUES RISE-UT SET-UT DAYLIGHT-HOURS NOON-DATE).
RISE-UT and SET-UT are hours after 00:00 UT on NOON-DATE, or NIL if the
sun does not rise or set.  DAYLIGHT-HOURS is 0 or 24 in the polar night
or day."
  (let* ((latitude (as-double latitude))
         (longitude (as-double longitude))
         (height (as-double depression))
         (exact-noon (solar-exact-local-noon date longitude))
         (noon-date (first exact-noon))
         (noon-ut (second exact-noon))
         (t0 (solar-julian-ut-centuries noon-date))
         (sidereal (solar-sidereal-time t0))
         (time (list t0 noon-ut))
         (equator (let ((rise (solar-moment -1 1d0 longitude time 0d0 sidereal))
                        (set (solar-moment 1 1d0 longitude time 0d0 sidereal)))
                    (if (and rise set) (- set rise) 12d0)))
         (northern-summer (> equator 12d0))
         (rise (solar-moment -1 latitude longitude time height sidereal))
         (set (solar-moment 1 latitude longitude time height sidereal))
         (daylight (cond ((and rise set) (- set rise))
                         ((or (and (plusp latitude) northern-summer)
                              (and (minusp latitude) (not northern-summer)))
                          24d0)
                         (t 0d0))))
    (values rise set daylight noon-date)))

(defun round-hours-to-minute (hours)
  (/ (round (* (as-double hours) 60d0)) 60d0))

(defun ut-hours-to-timestamp (date ut-hours)
  "UTC timestamp of UT-HOURS after 00:00 UT on Gregorian DATE.
UT-HOURS may lie outside [0, 24).  DATE's day is truncated to an integer."
  (let* ((total-seconds (round (* (as-double ut-hours) 3600d0)))
         (day-offset (floor total-seconds 86400))
         (sec-in-day (mod total-seconds 86400)))
    (multiple-value-bind (hour rem) (floor sec-in-day 3600)
      (multiple-value-bind (minute sec) (floor rem 60)
        (destructuring-bind (month day year)
            (gregorian-from-absolute
             (+ (absolute-from-gregorian
                 (list (extract-month date)
                       (truncate (extract-day date))
                       (extract-year date)))
                day-offset))
          (at:encode-timestamp 0 sec minute hour day month year
                               :timezone at:+utc-zone+))))))

(defvar *timezones-loaded* nil)

(defun ensure-timezones ()
  (unless *timezones-loaded*
    (at:reread-timezone-repository)
    (setf *timezones-loaded* t)))

(defun canonicalize-timezone (timezone)
  "Turn NIL, an IANA name, or an almighty-toki timezone into a timezone object."
  (cond ((null timezone) at:+utc-zone+)
        ((stringp timezone)
         (ensure-timezones)
         (or (at:find-timezone-by-location-name timezone)
             (error "Unknown IANA timezone ~S" timezone)))
        (t timezone)))

(defun timestamp-on-date-p (timestamp date timezone)
  (multiple-value-bind (nsec ss mm hh day month year)
      (at:decode-timestamp timestamp :timezone timezone)
    (declare (ignore nsec ss mm hh))
    (and (= month (extract-month date))
         (= day (truncate (extract-day date)))
         (= year (extract-year date)))))

(defun ut-to-local-timestamp (ut-date ut-hours timezone civil-date)
  "Round UT-HOURS on UT-DATE to the nearest minute and return a UTC timestamp
whose civil date in TIMEZONE is CIVIL-DATE, or NIL if it falls on another
date (date-line edge) or UT-HOURS is NIL."
  (when ut-hours
    (let* ((tz (canonicalize-timezone timezone))
           (ts (ut-hours-to-timestamp ut-date (round-hours-to-minute ut-hours))))
      (when (timestamp-on-date-p ts civil-date tz)
        ts))))

(defun sunrise-sunset (date latitude longitude
                       &key timezone (depression *sunset-depression*))
  "Local sunrise, sunset and daylight on Gregorian DATE at LATITUDE, LONGITUDE.

Returns (VALUES SUNRISE SUNSET DAYLIGHT-HOURS).  SUNRISE and SUNSET are
almighty-toki timestamps (UTC instants) or NIL if the sun does not rise or
set.  Decode them in TIMEZONE for civil clock time.  TIMEZONE is an IANA
name such as \"America/New_York\", an almighty-toki timezone, or NIL for UTC.

DEPRESSION is the sun's altitude in degrees at the contact; see
*SUNSET-DEPRESSION*."
  (multiple-value-bind (rise-ut set-ut daylight noon-date)
      (sunrise-sunset-ut date latitude longitude :depression depression)
    (values (ut-to-local-timestamp noon-date rise-ut timezone date)
            (ut-to-local-timestamp noon-date set-ut timezone date)
            daylight)))

(defun sunrise (date latitude longitude
                &key timezone (depression *sunset-depression*))
  "UTC timestamp of sunrise on DATE at LATITUDE, LONGITUDE, or NIL."
  (nth-value 0 (sunrise-sunset date latitude longitude
                               :timezone timezone :depression depression)))

(defun sunset (date latitude longitude
               &key timezone (depression *sunset-depression*))
  "UTC timestamp of sunset on DATE at LATITUDE, LONGITUDE, or NIL."
  (nth-value 1 (sunrise-sunset date latitude longitude
                               :timezone timezone :depression depression)))

(defun candle-lighting (date latitude longitude
                        &key timezone
                          (minutes *default-candle-minutes*)
                          (depression *sunset-depression*))
  "Candle lighting on DATE: SUNSET minus MINUTES (default 18).
NIL if the sun does not set.  The caller decides whether DATE is a
Friday or erev chag; this function always subtracts the offset."
  (let ((set (sunset date latitude longitude
                     :timezone timezone :depression depression)))
    (when set
      (at:timestamp- set minutes :minute))))

(defun havdalah-opinion (opinion)
  "Resolve OPINION to (VALUES DEPRESSION MINUTES); exactly one is non-NIL.
OPINION is a key of *HAVDALAH-OPINIONS*."
  (let ((spec (or (cdr (assoc opinion *havdalah-opinions*))
                  (error "Unknown havdalah opinion ~S.  Known opinions: ~{~S~^, ~}"
                         opinion (mapcar #'car *havdalah-opinions*)))))
    (values (getf spec :depression) (getf spec :minutes))))

(defun havdalah (date latitude longitude
                 &key timezone (opinion *default-havdalah-opinion*))
  "Nightfall on DATE at LATITUDE, LONGITUDE: tzeit hakochavim, when
Shabbat or a festival ends.  NIL if the sun does not set, or if
nightfall falls on another civil date.

OPINION names a reckoning in *HAVDALAH-OPINIONS*.  Unlike
CANDLE-LIGHTING, a minute opinion counts forward from sunset, so
nightfall may cross midnight; that is a valid result, not an error."
  (multiple-value-bind (depression minutes) (havdalah-opinion opinion)
    (if depression
        (sunset date latitude longitude
                :timezone timezone :depression depression)
        (let ((set (sunset date latitude longitude :timezone timezone)))
          (when set
            (at:timestamp+ set minutes :minute))))))

(defun sunrise-at (date location &key (depression *sunset-depression*))
  (sunrise date (location-latitude location) (location-longitude location)
           :timezone (location-timezone location) :depression depression))

(defun sunset-at (date location &key (depression *sunset-depression*))
  (sunset date (location-latitude location) (location-longitude location)
          :timezone (location-timezone location) :depression depression))

(defun sunrise-sunset-at (date location &key (depression *sunset-depression*))
  (sunrise-sunset date (location-latitude location) (location-longitude location)
                  :timezone (location-timezone location) :depression depression))

(defun candle-lighting-at (date location
                           &key (minutes *default-candle-minutes*)
                             (depression *sunset-depression*))
  (candle-lighting date (location-latitude location) (location-longitude location)
                   :timezone (location-timezone location)
                   :minutes minutes
                   :depression depression))

(defun havdalah-at (date location &key (opinion *default-havdalah-opinion*))
  (havdalah date (location-latitude location) (location-longitude location)
            :timezone (location-timezone location)
            :opinion opinion))
