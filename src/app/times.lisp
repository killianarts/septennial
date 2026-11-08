;;;; times.lisp --- Candle lighting and havdalah, at a place, as clock times.
;;;;
;;;; CALENDAR/REST-DAYS knows which days are rest days and when their
;;;; candles and havdalah fall; this asks it for a PLACE, keeps the answer
;;;; (the calendar asks for a whole month every time it is drawn), and
;;;; prints the times on the place's own clock.  In Israel a festival is
;;;; kept one day, so the place decides that too.

(uiop:define-package #:shemittah-app/times
  (:use #:cl)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/rest-days
                #:candle-lighting-for
                #:havdalah-for
                #:rest-day-p)
  (:import-from #:shemittah-app/dates
                #:weekday)
  (:import-from #:shemittah/visualization/labels
                #:gregorian-label)
  (:import-from #:shemittah-app/places
                #:place-city
                #:place-country
                #:place-israel-p
                #:place-location
                #:place-minutes
                #:place-timezone)
  (:local-nicknames (#:lt #:local-time))
  (:export #:evening-candles
           #:day-havdalah
           #:observance-times))

(in-package #:shemittah-app/times)

(defvar *times* (make-hash-table :test 'equal)
  "(COUNTRY CITY KIND ABSOLUTE) -> what the function of KIND gave.")

(defmacro remembering ((place kind absolute) &body body)
  `(let ((key (list (place-country ,place) (place-city ,place) ,kind ,absolute)))
     (multiple-value-bind (value found) (gethash key *times*)
       (if found
           (values-list value)
           (values-list (setf (gethash key *times*) (multiple-value-list (progn ,@body))))))))

(defun clock (timestamp place)
  "\"16:23\", TIMESTAMP on PLACE's clock; NIL for NIL (the sun does not set)."
  (when timestamp
    (let ((zone (or (lt:find-timezone-by-location-name (place-timezone place))
                    (progn (lt:reread-timezone-repository)
                           (lt:find-timezone-by-location-name (place-timezone place))))))
      (multiple-value-bind (nsec sec minute hour)
          (lt:decode-timestamp timestamp :timezone zone)
        (declare (ignore nsec sec))
        (format nil "~2,'0d:~2,'0d" hour minute)))))

(defun rest-day-at-p (absolute place)
  (rest-day-p absolute :israel (place-israel-p place)))

(defun evening-candles (absolute place)
  "When the candles are lit on the evening of ABSOLUTE at PLACE, as
\"16:23\", or NIL when the next day is not a rest day.  Second value true
when they are lit after nightfall, from a flame already burning, because
ABSOLUTE is itself a rest day."
  (remembering (place :candles absolute)
    (when (rest-day-at-p (1+ absolute) place)
      (multiple-value-bind (time after-nightfall)
          (candle-lighting-for (1+ absolute) (place-location place)
                               :minutes (place-minutes place)
                               :israel (place-israel-p place))
        (values (clock time place) after-nightfall)))))

(defun day-havdalah (absolute place)
  "Havdalah at the end of ABSOLUTE at PLACE, as \"17:25\", when ABSOLUTE is
the last of a run of rest days; otherwise NIL."
  (remembering (place :havdalah absolute)
    (when (and (rest-day-at-p absolute place)
               (not (rest-day-at-p (1+ absolute) place)))
      (clock (havdalah-for absolute (place-location place) :israel (place-israel-p place))
             place))))

(defun observance-times (absolute place)
  "When the rest day ABSOLUTE begins and ends at PLACE, as a plist:
:CANDLES-DAY and :CANDLES (\"Friday 6 Nov 2026\", \"16:22\"), :AFTER-NIGHTFALL
when they are lit from a flame already burning, and :HAVDALAH-DAY and
:HAVDALAH for the end of the whole run of rest days.  NIL when ABSOLUTE is
not a rest day there."
  (when (rest-day-at-p absolute place)
    (let* ((eve (1- absolute))
           (end (loop :for day :from absolute
                      :while (rest-day-at-p (1+ day) place)
                      :finally (return day))))
      (flet ((day (absolute)
               (format nil "~a ~a" (weekday absolute)
                       (gregorian-label (gregorian-from-absolute absolute)))))
        (multiple-value-bind (candles after-nightfall) (evening-candles eve place)
          (list :candles-day (day eve)
                :candles (or candles "—")
                :after-nightfall after-nightfall
                :havdalah-day (day end)
                :havdalah (or (day-havdalah end place) "—")))))))
