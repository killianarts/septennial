(defpackage #:almighty-toki/properties
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:ensure-toki
                #:resolve-tz-or-default)
  (:import-from #:almighty-toki/local-time
                #:now
                #:timestamp-year
                #:timestamp-month
                #:timestamp-day
                #:timestamp-hour
                #:timestamp-minute
                #:timestamp-second
                #:timestamp-millisecond
                #:timestamp-microsecond
                #:timestamp-century
                #:timestamp-decade
                #:timestamp-millennium
                #:timestamp-day-of-week
                #:timestamp-subtimezone
                #:timestamp-to-unix
                #:timestamp-to-universal
                #:timestamp-minimum
                #:timestamp-maximum
                #:unix-to-timestamp
                #:timestamp-whole-year-difference
                #:with-decoded-timestamp
                #:days-in-month
                #:*default-timezone*
                #:+day-names+
                #:+utc-zone+
                #:nsec-of)
  (:export #:year
           #:month
           #:day
           #:hour
           #:minute
           #:sec
           #:day-of-week
           #:day-name
           #:millisecond
           #:microsecond
           #:century
           #:decade
           #:millennium
           #:to-unix
           #:to-universal
           #:earliest
           #:latest
           #:quarter
           #:day-of-year
           #:week-of-month
           #:week-of-year
           #:days-in-month-of
           #:age
           #:offset-seconds
           #:dst?
           #:average))

(in-package #:almighty-toki/properties)

;;; --- Short field accessors ---

(macrolet ((define-tz-accessor (name delegate doc)
             `(defun ,name (ts &key timezone)
                ,doc
                (,delegate ts :timezone (resolve-tz-or-default timezone)))))
  (define-tz-accessor year timestamp-year
    "Return the calendar year of TS.")
  (define-tz-accessor month timestamp-month
    "Return the calendar month of TS (1-12).")
  (define-tz-accessor day timestamp-day
    "Return the day of the month of TS (1-31).")
  (define-tz-accessor hour timestamp-hour
    "Return the hour of TS (0-23).")
  (define-tz-accessor minute timestamp-minute
    "Return the minute of TS (0-59).")
  (define-tz-accessor sec timestamp-second
    "Return the second of TS (0-59).")
  (define-tz-accessor century timestamp-century
    "Return the ordinal century of TS (e.g. 21 for 2026).")
  (define-tz-accessor decade timestamp-decade
    "Return the cardinal decade of TS (e.g. 202 for 2026).")
  (define-tz-accessor millennium timestamp-millennium
    "Return the ordinal millennium of TS (e.g. 3 for 2026)."))

(defun day-of-week (ts &key timezone)
  "Return the ISO day of week for TS (0=Monday, 6=Sunday).
Unlike almighty-toki/local-time:timestamp-day-of-week, which uses 0=Sunday."
  (mod (1- (timestamp-day-of-week ts :timezone (resolve-tz-or-default timezone))) 7))

(defun day-name (ts &key timezone)
  "Return the English weekday name for TS (e.g. \"Monday\")."
  (aref +day-names+ (timestamp-day-of-week ts :timezone (resolve-tz-or-default timezone))))

(defun millisecond (ts)
  "Return the millisecond component of TS (0-999)."
  (timestamp-millisecond ts))

(defun microsecond (ts)
  "Return the microsecond component of TS (0-999999)."
  (timestamp-microsecond ts))

;;; --- Conversions ---

(defun to-unix (ts)
  "Return seconds since the Unix epoch (1970-01-01 00:00:00 UTC)."
  (timestamp-to-unix ts))

(defun to-universal (ts)
  "Return seconds since the universal time epoch (1900-01-01 00:00:00 UTC)."
  (timestamp-to-universal ts))

;;; --- Min/Max ---

(defun earliest (&rest timestamps)
  "Return the earliest (minimum) of TIMESTAMPS as a toki."
  (ensure-toki (apply #'timestamp-minimum timestamps)))

(defun latest (&rest timestamps)
  "Return the latest (maximum) of TIMESTAMPS as a toki."
  (ensure-toki (apply #'timestamp-maximum timestamps)))

;;; --- Derived properties ---

(defun quarter (ts &key timezone)
  "Return which quarter of the year TS falls in (1-4)."
  (ceiling (timestamp-month ts :timezone (resolve-tz-or-default timezone)) 3))

(defun day-of-year (ts &key timezone)
  "Return the ordinal day of the year for TS (1-366)."
  (with-decoded-timestamp (:day day :month month :year year
                           :timezone (resolve-tz-or-default timezone))
      ts
    (+ day
       (loop for m from 1 below month
             sum (days-in-month m year)))))

(defun week-of-month (ts &key timezone)
  "Return which week of the month TS falls in (1-6).
Week 1 contains day 1. A new week starts each Monday."
  (with-decoded-timestamp (:day day :day-of-week dow-lt
                           :timezone (resolve-tz-or-default timezone))
      ts
    (let ((first-dow-iso (mod (- (mod (1- dow-lt) 7) (1- day)) 7)))
      (1+ (floor (+ day first-dow-iso -1) 7)))))

(defun iso-weeks-in-year (year)
  "Return the number of ISO 8601 weeks in Gregorian YEAR (52 or 53)."
  (let* ((jan1 (almighty-toki/local-time:encode-timestamp
                0 0 0 0 1 1 year :timezone +utc-zone+))
         (dow-lt (timestamp-day-of-week jan1 :timezone +utc-zone+))
         (dow-iso (if (zerop dow-lt) 7 dow-lt))
         (leap-p (= (days-in-month 2 year) 29)))
    (if (or (= dow-iso 4) (and leap-p (= dow-iso 3)))
        53
        52)))

(defun week-of-year (ts &key timezone)
  "Return the ISO week number for TS (1-53).
Uses ISO 8601 week numbering: week 1 contains the first Thursday of the year."
  (let* ((tz (resolve-tz-or-default timezone))
         (year (timestamp-year ts :timezone tz))
         (doy (day-of-year ts :timezone tz))
         ;; Day of week: local-time 0=Sun, convert to ISO 1=Mon..7=Sun
         (dow-lt (timestamp-day-of-week ts :timezone tz))
         (dow-iso (if (zerop dow-lt) 7 dow-lt))
         (thursday-doy (+ doy (- 4 dow-iso)))
         (week (ceiling thursday-doy 7)))
    (cond
      ((<= week 0) (iso-weeks-in-year (1- year)))
      ((> week 52) (if (= (iso-weeks-in-year year) 53) 53 1))
      (t week))))

(defun days-in-month-of (ts &key timezone)
  "Return the number of days in the month of TS."
  (with-decoded-timestamp (:month month :year year
                           :timezone (resolve-tz-or-default timezone))
      ts
    (days-in-month month year)))

(defun age (birthdate &key timezone)
  "Return whole years from BIRTHDATE to now."
  (let ((*default-timezone* (resolve-tz-or-default timezone)))
    (timestamp-whole-year-difference (now) birthdate)))

(defun offset-seconds (ts &key timezone)
  "Return the UTC offset in seconds for TS in TIMEZONE."
  (nth-value 0 (timestamp-subtimezone ts (resolve-tz-or-default timezone))))

(defun dst? (ts &key timezone)
  "Return T if Daylight Saving Time is active for TS in TIMEZONE."
  (nth-value 1 (timestamp-subtimezone ts (resolve-tz-or-default timezone))))

(defun average (ts1 ts2)
  "Return the midpoint timestamp between TS1 and TS2."
  (let* ((ns1 (+ (* (timestamp-to-unix ts1) 1000000000) (nsec-of ts1)))
         (ns2 (+ (* (timestamp-to-unix ts2) 1000000000) (nsec-of ts2)))
         (mid (floor (+ ns1 ns2) 2)))
    (multiple-value-bind (secs nsec) (floor mid 1000000000)
      (ensure-toki (unix-to-timestamp secs :nsec nsec)))))
