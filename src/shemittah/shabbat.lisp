;;;; shabbat.lisp --- Candles, readings and havdalah, joined.
;;;;
;;;; The rest of the library answers one question each: HEBREW-FROM-ABSOLUTE
;;;; converts a date, SHEMITTAH-READING names a leining, CANDLE-LIGHTING and
;;;; HAVDALAH give clock times.  Nothing joins them, so a caller wanting the
;;;; ordinary practical answer -- when do candles go, what do we read, when
;;;; is havdalah -- has to convert between four representations by hand:
;;;; absolute days for the cycle, Gregorian (month day year) for the solar
;;;; code, Hebrew for the date itself, and almighty-toki timestamps for
;;;; the clock.
;;;;
;;;; OBSERVANCE returns a whole run of rest days, as CALENDAR/REST-DAYS
;;;; defines them; SHABBAT is the common special case, and reports the
;;;; run's times rather than the bare Saturday's.

(uiop:define-package #:shemittah/shabbat
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute
                #:hebrew-month-name)
  (:import-from #:calendar/solar
                #:*default-candle-minutes*
                #:*default-havdalah-opinion*
                #:havdalah
                #:havdalah-at
                #:havdalah-opinion
                #:location
                #:location-timezone)
  (:import-from #:calendar/rest-days
                #:*israel*
                #:candle-lighting-for
                #:havdalah-for
                #:next-rest-day
                #:observance-bounds
                #:rest-day-name
                #:rest-day-p
                #:shabbat-day-p
                #:yom-tov)
  (:import-from #:shemittah/readings
                #:shemittah-reading
                #:shemittah-readings
                #:shemittah-shabbat
                #:torah-reading-occasion
                #:torah-reading-prophets
                #:torah-reading-seder
                #:torah-reading-torah
                #:torah-reading-verses)
  (:local-nicknames (#:at #:almighty-toki))
  (:export #:*default-location*
           ;; The summaries.
           #:observance
           #:observance-p
           #:observance-start
           #:observance-end
           #:observance-days
           #:observance-havdalah
           #:observance-havdalah-date
           #:observance-location
           #:observance-day-p
           #:observance-day-absolute
           #:observance-day-hebrew-date
           #:observance-day-gregorian-date
           #:observance-day-name
           #:observance-day-shabbat-p
           #:observance-day-yom-tov
           #:observance-day-candles
           #:observance-day-candles-after-nightfall-p
           #:observance-day-reading
           #:shabbat
           #:shabbat-p
           #:shabbat-absolute
           #:shabbat-hebrew-date
           #:shabbat-gregorian-date
           #:shabbat-erev-date
           #:shabbat-candles
           #:shabbat-candles-after-nightfall-p
           #:shabbat-havdalah
           #:shabbat-havdalah-date
           #:shabbat-reading
           #:shabbat-readings
           #:shabbat-occasion
           #:shabbat-yom-tov
           #:shabbat-location
           #:format-shabbat
           #:format-observance))

(in-package #:shemittah/shabbat)

(defvar *default-location*
  nil
  "LOCATION used by SHABBAT and OBSERVANCE when none is given.  NIL means no
solar times are computed, and the candle and havdalah slots stay NIL.")

;;; A run of rest days.

(defstruct (observance-day (:constructor %make-observance-day)
                           (:conc-name observance-day-))
  "One rest day inside an OBSERVANCE.

CANDLES is when its candles are lit, on the evening before; when
CANDLES-AFTER-NIGHTFALL-P it is nightfall of the previous day rather than
before sunset.  READING is the list of readings, as from SHEMITTAH-READING,
filled in only on a Shabbat, since the shemittah table is indexed by
Shabbatot and says nothing about a weekday yom tov."
  absolute
  hebrew-date
  gregorian-date
  name
  shabbat-p
  yom-tov
  candles
  candles-after-nightfall-p
  reading)

(defstruct (observance (:constructor %make-observance)
                       (:conc-name observance-))
  "A contiguous run of rest days, with one HAVDALAH at the end of it.

START and END are absolute dates and DAYS holds one OBSERVANCE-DAY each,
in order.  A lone Shabbat is a run of one."
  start
  end
  days
  havdalah
  havdalah-date
  location)

;;; SHEMITTAH's rule for a bare list, repeated so OBSERVANCE can take the
;;; same arguments without reaching into that package.

(defun to-absolute (date calendar)
  (etypecase date
    (integer date)
    (cons (ecase (if (eq calendar :auto)
                     (if (>= (extract-year date) 4000) :hebrew :gregorian)
                     calendar)
            (:hebrew (absolute-from-hebrew date))
            (:gregorian (absolute-from-gregorian date))))))

(defun observance (date &key (location *default-location*)
                          (calendar :auto)
                          (candle-minutes *default-candle-minutes*)
                          (havdalah-opinion *default-havdalah-opinion*)
                          (israel *israel*))
  "The run of rest days on or after DATE.

DATE is a Hebrew (month day year) list, a Gregorian one, or an absolute day
number; years 4000 and later count as Hebrew when CALENDAR is :AUTO.  A
weekday yields the next run, which may be a festival rather than the coming
Shabbat.  A date inside a run yields that whole run, from its first day.

Without a LOCATION the solar slots stay NIL and only the dates and readings
are filled in."
  (let ((first-day (next-rest-day (to-absolute date calendar) :israel israel)))
    (multiple-value-bind (start end) (observance-bounds first-day :israel israel)
      (multiple-value-bind (havdalah-time havdalah-date)
          (if location
              (havdalah-for end location
                            :opinion havdalah-opinion :israel israel)
              (values nil (gregorian-from-absolute end)))
        (%make-observance
         :start start
         :end end
         :days (loop for day from start to end
                     collect (multiple-value-bind (candles after-nightfall)
                                 (if location
                                     (candle-lighting-for
                                      day location
                                      :minutes candle-minutes
                                      :opinion havdalah-opinion
                                      :israel israel)
                                     (values nil nil))
                               (%make-observance-day
                                :absolute day
                                :hebrew-date (hebrew-from-absolute day)
                                :gregorian-date (gregorian-from-absolute day)
                                :name (rest-day-name day :israel israel)
                                :shabbat-p (shabbat-day-p day)
                                :yom-tov (yom-tov day :israel israel)
                                :candles candles
                                :candles-after-nightfall-p after-nightfall
                                :reading (when (shabbat-day-p day)
                                           (shemittah-reading day)))))
         :havdalah havdalah-time
         :havdalah-date havdalah-date
         :location location)))))

;;; The common case.

(defstruct (shabbat (:constructor %make-shabbat)
                    (:conc-name shabbat-))
  "Everything this system knows about one Shabbat.

ABSOLUTE is the Saturday; EREV-DATE is the Friday before it, as a
Gregorian (month day year).  CANDLES and HAVDALAH are almighty-toki
timestamps -- UTC instants, to be decoded in the location's timezone -- or
NIL when no LOCATION was given or the sun does not set there that day.
READING is the list of readings read that day, as from SHEMITTAH-READING --
two sedarim when the chart combines them -- and READINGS every entry the
table holds for the day; both are NIL outside the dated range of
CALENDAR/SHEMITTAH.

HAVDALAH is the end of the whole run of rest days, so when a yom tov begins
as Shabbat goes out it is the end of that festival, and HAVDALAH-DATE is
then a later day than GREGORIAN-DATE."
  absolute
  hebrew-date
  gregorian-date
  erev-date
  candles
  candles-after-nightfall-p
  havdalah
  havdalah-date
  reading
  readings
  occasion
  yom-tov
  location)

(defun shabbat (date &key (location *default-location*)
                       (calendar :auto)
                       (candle-minutes *default-candle-minutes*)
                       (havdalah-opinion *default-havdalah-opinion*)
                       (israel *israel*))
  "Summarise the Shabbat on or after DATE.

DATE is a Hebrew (month day year) list, a Gregorian one, or an absolute day
number, as for SHEMITTAH-READING; years 4000 and later count as Hebrew when
CALENDAR is :AUTO.  A weekday therefore yields the Shabbat that is coming,
and a Saturday yields itself.  Unlike OBSERVANCE, this always lands on a
Saturday and never on a weekday festival.

LOCATION is a CALENDAR/SOLAR:LOCATION.  Without one the solar slots stay
NIL and only the date and the readings are filled in."
  (let* ((saturday (shemittah-shabbat date calendar))
         (gregorian (gregorian-from-absolute saturday))
         (erev (gregorian-from-absolute (1- saturday)))
         (readings (shemittah-readings saturday))
         (reading (and readings (shemittah-reading readings))))
    (multiple-value-bind (candles after-nightfall)
        (if location
            (candle-lighting-for saturday location
                                 :minutes candle-minutes
                                 :opinion havdalah-opinion
                                 :israel israel)
            (values nil nil))
      (let* ((run-end (nth-value 1 (observance-bounds saturday :israel israel)))
             (havdalah-date (gregorian-from-absolute run-end)))
        (%make-shabbat
         :absolute saturday
         :hebrew-date (hebrew-from-absolute saturday)
         :gregorian-date gregorian
         :erev-date erev
         :candles candles
         :candles-after-nightfall-p after-nightfall
         :havdalah (when location
                     (havdalah-at havdalah-date location
                                  :opinion havdalah-opinion))
         :havdalah-date havdalah-date
         :reading reading
         :readings readings
         :occasion (some #'torah-reading-occasion reading)
         :yom-tov (yom-tov saturday :israel israel)
         :location location)))))

;;; Display.

(defun local-hm (timestamp location)
  "Civil HH:MM of TIMESTAMP at LOCATION, or NIL."
  (when timestamp
    (multiple-value-bind (nsec sec minute hour)
        (at:decode-timestamp
         timestamp
         :timezone (calendar/solar::canonicalize-timezone
                    (location-timezone location)))
      (declare (ignore nsec sec))
      (format nil "~2,'0d:~2,'0d" hour minute))))

(defun hebrew-date-string (hebrew)
  (format nil "~d ~a ~d"
          (extract-day hebrew)
          (hebrew-month-name (extract-month hebrew) (extract-year hebrew))
          (extract-year hebrew)))

(defun format-reading (readings stream)
  "Print READINGS, a list as from SHEMITTAH-READING: one block per reading,
then the occasions they name."
  (dolist (reading readings)
    (when (torah-reading-seder reading)
      (format stream "  Seder ~d~%" (torah-reading-seder reading)))
    (format stream "  Torah     ~a~%"
            (or (torah-reading-verses reading)
                (torah-reading-torah reading)
                "--"))
    (when (torah-reading-prophets reading)
      (format stream "  Haftarah  ~a~%" (torah-reading-prophets reading))))
  (dolist (occasion (remove-duplicates
                     (remove nil (mapcar #'torah-reading-occasion readings))
                     :test #'equal :from-end t))
    (format stream "  Occasion  ~a~%" occasion)))

(defun format-shabbat (shabbat &optional (stream *standard-output*))
  "Print SHABBAT as a short practical summary."
  (let ((reading (shabbat-reading shabbat))
        (location (shabbat-location shabbat)))
    (format stream "~&Shabbat ~a~@[ (~a)~]~%"
            (hebrew-date-string (shabbat-hebrew-date shabbat))
            (shabbat-yom-tov shabbat))
    (when location
      (format stream "  Candles   ~a~@[ ~a~]~%"
              (or (local-hm (shabbat-candles shabbat) location) "--")
              (and (shabbat-candles-after-nightfall-p shabbat)
                   "(after nightfall)"))
      (format stream "  Havdalah  ~a~@[ ~a~]~%"
              (or (local-hm (shabbat-havdalah shabbat) location) "--")
              (and (not (equal (shabbat-havdalah-date shabbat)
                               (shabbat-gregorian-date shabbat)))
                   (format nil "(~{~d/~d/~d~})"
                           (shabbat-havdalah-date shabbat)))))
    (if (null reading)
        (format stream "  (outside the dated shemittah table)~%")
        (format-reading reading stream))
    shabbat))

(defun format-observance (observance &optional (stream *standard-output*))
  "Print OBSERVANCE, one block per rest day, with the closing havdalah."
  (let ((location (observance-location observance)))
    (dolist (day (observance-days observance))
      (format stream "~&~a ~a~%"
              (observance-day-name day)
              (hebrew-date-string (observance-day-hebrew-date day)))
      (when location
        (format stream "  Candles   ~a~@[ ~a~]~%"
                (or (local-hm (observance-day-candles day) location) "--")
                (and (observance-day-candles-after-nightfall-p day)
                     "(after nightfall)")))
      (when (observance-day-reading day)
        (format-reading (observance-day-reading day) stream)))
    (when location
      (format stream "~&Havdalah    ~a~%"
              (or (local-hm (observance-havdalah observance) location) "--")))
    observance))

(defmethod print-object ((shabbat shabbat) stream)
  (print-unreadable-object (shabbat stream :type t)
    (format stream "~a~@[ ~a~]"
            (hebrew-date-string (shabbat-hebrew-date shabbat))
            (or (shabbat-yom-tov shabbat) (shabbat-occasion shabbat)))))

(defmethod print-object ((observance observance) stream)
  (print-unreadable-object (observance stream :type t)
    (format stream "~{~a~^ + ~}"
            (mapcar #'observance-day-name (observance-days observance)))))
