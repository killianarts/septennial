;;;; solar.lisp --- Tests for calendar/solar.
;;;;
;;;; Reference civil times are GNU Emacs  solar-sunrise-sunset  with
;;;; the same USNO 1984 depression of -0.61 degrees, rounded to the
;;;; minute.  Hebcal uses -0.833 degrees; those checks allow two
;;;; minutes.
;;;;
;;;; The havdalah checks are mostly definitional -- a degree opinion is
;;;; sunset at that depression, a minute opinion is that offset from
;;;; sunset -- plus the seasonal behaviour that distinguishes the two.

(defpackage #:calendar/solar-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from #:calendar
                #:candle-lighting
                #:havdalah
                #:havdalah-at
                #:make-location
                #:sunrise-sunset
                #:sunset
                #:sunset-at)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:calendar/solar-tests)

(def-suite :calendar/solar
  :description "Sunrise, sunset, candle lighting and havdalah.")

(in-suite :calendar/solar)

(defun local-hm (timestamp timezone)
  "Civil (hour minute) of TIMESTAMP in TIMEZONE."
  (multiple-value-bind (nsec ss mm hh)
      (at:decode-timestamp timestamp :timezone (calendar/solar::canonicalize-timezone timezone))
    (declare (ignore nsec ss))
    (list hh mm)))

(defun minutes-apart (hm-a hm-b)
  (abs (- (+ (* (first hm-a) 60) (second hm-a))
          (+ (* (first hm-b) 60) (second hm-b)))))

(defun minutes-after (later earlier)
  "Whole minutes from EARLIER to LATER."
  (round (at:timestamp-difference later earlier) 60))

;;; New York City.

(defparameter *nyc-lat* 40.7128d0)
(defparameter *nyc-lon* -74.006d0)
(defparameter *nyc-tz* "America/New_York")

(test nyc-2026-09-20
  "Emacs: 6:43am / 6:55pm EDT."
  (multiple-value-bind (rise set daylight)
      (sunrise-sunset '(9 20 2026) *nyc-lat* *nyc-lon* :timezone *nyc-tz*)
    (is (equal '(6 43) (local-hm rise *nyc-tz*)))
    (is (equal '(18 55) (local-hm set *nyc-tz*)))
    (is (< (abs (- daylight 12.21d0)) 0.02d0))))

(test nyc-2026-06-21
  "Emacs: 5:26am / 8:30pm EDT."
  (multiple-value-bind (rise set)
      (sunrise-sunset '(6 21 2026) *nyc-lat* *nyc-lon* :timezone *nyc-tz*)
    (is (equal '(5 26) (local-hm rise *nyc-tz*)))
    (is (equal '(20 30) (local-hm set *nyc-tz*)))))

(test nyc-2026-12-21
  "Emacs: 7:18am / 4:30pm EST."
  (multiple-value-bind (rise set)
      (sunrise-sunset '(12 21 2026) *nyc-lat* *nyc-lon* :timezone *nyc-tz*)
    (is (equal '(7 18) (local-hm rise *nyc-tz*)))
    (is (equal '(16 30) (local-hm set *nyc-tz*)))))

(test nyc-friday-candles-2026-09-18
  "Emacs sunset 6:59pm EDT; 18 minutes earlier is 6:41pm, matching hebcal."
  (let ((set (sunset '(9 18 2026) *nyc-lat* *nyc-lon* :timezone *nyc-tz*))
        (candles (candle-lighting '(9 18 2026) *nyc-lat* *nyc-lon*
                                  :timezone *nyc-tz*)))
    (is (equal '(18 59) (local-hm set *nyc-tz*)))
    (is (equal '(18 41) (local-hm candles *nyc-tz*)))))

;;; Jerusalem.

(defparameter *jer-lat* 31.7683d0)
(defparameter *jer-lon* 35.2137d0)
(defparameter *jer-tz* "Asia/Jerusalem")

(test jerusalem-2026-09-20
  "Emacs: 6:27am / 6:38pm IDT."
  (multiple-value-bind (rise set)
      (sunrise-sunset '(9 20 2026) *jer-lat* *jer-lon* :timezone *jer-tz*)
    (is (equal '(6 27) (local-hm rise *jer-tz*)))
    (is (equal '(18 38) (local-hm set *jer-tz*)))))

;;; Polar day and night at Tromsø.

(defparameter *tos-lat* 69.6492d0)
(defparameter *tos-lon* 18.9553d0)
(defparameter *tos-tz* "Europe/Oslo")

(test tromso-polar-night
  (multiple-value-bind (rise set daylight)
      (sunrise-sunset '(12 21 2026) *tos-lat* *tos-lon* :timezone *tos-tz*)
    (is (null rise))
    (is (null set))
    (is (zerop daylight))))

(test tromso-polar-day
  (multiple-value-bind (rise set daylight)
      (sunrise-sunset '(6 21 2026) *tos-lat* *tos-lon* :timezone *tos-tz*)
    (is (null rise))
    (is (null set))
    (is (= 24 daylight))))

;;; hebcal uses depression -0.833.  Allow two minutes.

(test nyc-hebcal-depression
  "hebcal NYC 2026-09-20 sunset 6:56pm EDT."
  (let ((set (sunset '(9 20 2026) *nyc-lat* *nyc-lon*
                     :timezone *nyc-tz*
                     :depression -0.833d0)))
    (is (<= (minutes-apart (local-hm set *nyc-tz*) '(18 56)) 2))))

(test location-wrapper
  (let ((nyc (make-location :latitude *nyc-lat*
                            :longitude *nyc-lon*
                            :timezone *nyc-tz*
                            :name "New York")))
    (is (equal '(18 55)
               (local-hm (sunset-at '(9 20 2026) nyc) *nyc-tz*)))))


;;; Havdalah.  Saturday 19 September 2026 in New York: sunset 6:57pm EDT.

(test havdalah-opinions-are-ordered
  "Nightfall comes later as the opinion grows more stringent."
  (flet ((tzeit (opinion)
           (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                     :timezone *nyc-tz* :opinion opinion)))
    (let ((geonim (tzeit :geonim))
          (standard (tzeit :standard))
          (tam (tzeit :rabbeinu-tam)))
      (is (at:timestamp< geonim standard))
      (is (at:timestamp< standard tam)))))

(test havdalah-standard-is-eight-and-a-half-degrees
  "A degree opinion is exactly sunset at that depression."
  (is (at:timestamp= (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                               :timezone *nyc-tz* :opinion :standard)
                     (sunset '(9 19 2026) *nyc-lat* *nyc-lon*
                             :timezone *nyc-tz* :depression -8.5d0))))

(test havdalah-fixed-minutes-count-from-sunset
  "A minute opinion is a flat offset from sunset at *SUNSET-DEPRESSION*."
  (let ((set (sunset '(9 19 2026) *nyc-lat* *nyc-lon* :timezone *nyc-tz*)))
    (is (= 42 (minutes-after (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                                       :timezone *nyc-tz* :opinion :fixed-42)
                             set)))
    (is (= 50 (minutes-after (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                                       :timezone *nyc-tz* :opinion :fixed-50)
                             set)))
    (is (= 72 (minutes-after (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                                       :timezone *nyc-tz* :opinion :rabbeinu-tam)
                             set)))))

(test havdalah-degrees-track-the-season
  "Twilight is shortest when the sun sets steepest, near the equinox, and
longest at the solstice; a minute opinion does not move."
  (flet ((interval (date opinion)
           (minutes-after (havdalah date *nyc-lat* *nyc-lon*
                                    :timezone *nyc-tz* :opinion opinion)
                          (sunset date *nyc-lat* *nyc-lon* :timezone *nyc-tz*))))
    (is (< (interval '(9 19 2026) :geonim)
           (interval '(12 19 2026) :geonim)))
    (is (< (interval '(9 19 2026) :standard)
           (interval '(12 19 2026) :standard)))
    (is (= (interval '(9 19 2026) :fixed-42)
           (interval '(12 19 2026) :fixed-42)))))

(test havdalah-nyc-2026-09-19
  "Regression: the five opinions on a NYC Saturday near the equinox."
  (flet ((tzeit (opinion)
           (local-hm (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                               :timezone *nyc-tz* :opinion opinion)
                     *nyc-tz*)))
    (is (equal '(19 31) (tzeit :geonim)))
    (is (equal '(19 39) (tzeit :standard)))
    (is (equal '(19 39) (tzeit :fixed-42)))
    (is (equal '(19 47) (tzeit :fixed-50)))
    (is (equal '(20 9) (tzeit :rabbeinu-tam)))))

(test havdalah-unknown-opinion-signals-error
  (signals error (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                           :timezone *nyc-tz* :opinion :no-such-opinion)))

(test havdalah-defaults-to-standard
  (is (at:timestamp= (havdalah '(9 19 2026) *nyc-lat* *nyc-lon* :timezone *nyc-tz*)
                     (havdalah '(9 19 2026) *nyc-lat* *nyc-lon*
                               :timezone *nyc-tz* :opinion :standard))))

(test havdalah-at-wrapper
  (let ((nyc (make-location :latitude *nyc-lat*
                            :longitude *nyc-lon*
                            :timezone *nyc-tz*
                            :name "New York")))
    (is (equal '(19 39) (local-hm (havdalah-at '(9 19 2026) nyc) *nyc-tz*)))))
