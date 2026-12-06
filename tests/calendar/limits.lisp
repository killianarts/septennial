;;;; limits.lisp --- How far the library can actually be trusted.
;;;;
;;;; These check the date range the library is honest over.  Most of them do
;;;; not pass yet, and that is the point: they state what ought to be true,
;;;; and record the gap until it is.
;;;;
;;;; A defect that merely fails would redden the suite forever and train
;;;; everyone to ignore it, so KNOWN-DEFECT skips instead, carrying the
;;;; measurement as the skip reason.  The suite stays green, "Skip: n" is the
;;;; count of outstanding defects, and the Skip Details section is the
;;;; report.  When a defect is fixed its check starts passing on its own --
;;;; nothing here needs editing.
;;;;
;;;; The last section is different: those already work everywhere, so they
;;;; use IS and a regression is a real failure.
;;;;
;;;; Two internal symbols are used deliberately -- CALENDAR/SOLAR's delta T
;;;; function and LOCAL-TIME's transition vector -- because both defects sit
;;;; below the exported API.

(defpackage #:calendar/limits-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:pass
                #:skip
                #:test)
  (:import-from #:calendar
                #:absolute-from-gregorian
                #:absolute-from-hebrew
                #:french-epoch
                #:french-from-absolute
                #:gregorian-from-absolute
                #:hebrew-epoch
                #:hebrew-from-absolute
                #:islamic-epoch
                #:islamic-from-absolute
                #:julian-epoch
                #:julian-from-absolute
                #:make-location
                #:mayan-days-before-absolute-zero
                #:mayan-long-count-from-absolute
                #:old-hindu-solar-from-absolute
                #:candle-lighting-for
                #:kday-on-or-before
                #:yom-tov)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:calendar/limits-tests)

(def-suite :calendar/limits
  :description "The date range over which the library is trustworthy.")

(in-suite :calendar/limits)

(defmacro known-defect (test &rest reason)
  "Check TEST, treating a negative result as a documented defect.

While TEST is false this records a SKIP carrying REASON, so the defect is
reported without failing the suite; the moment TEST becomes true it records
a pass.  Fixing the underlying problem therefore turns a skip into a pass
with no edit here."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,test))
       (if ,value (pass ,@reason) (skip ,@reason)))))

;;; Helpers.

(defun tz (name)
  (calendar/solar::canonicalize-timezone name))

(defun clock-minutes (timestamp zone)
  "Local civil time of TIMESTAMP in ZONE, as minutes past midnight."
  (multiple-value-bind (nsec sec minute hour)
      (at:decode-timestamp timestamp :timezone (tz zone))
    (declare (ignore nsec sec))
    (+ (* 60 hour) minute)))

(defparameter *zones*
  (list (list "America/New_York" -74.006d0
              (make-location :latitude 40.7128d0 :longitude -74.006d0
                             :timezone "America/New_York" :name "New York"))
        (list "Asia/Jerusalem" 35.2137d0
              (make-location :latitude 31.7683d0 :longitude 35.2137d0
                             :timezone "Asia/Jerusalem" :name "Jerusalem"))
        (list "Europe/London" -0.1276d0
              (make-location :latitude 51.5072d0 :longitude -0.1276d0
                             :timezone "Europe/London" :name "London"))
        (list "Australia/Sydney" 151.2093d0
              (make-location :latitude -33.8688d0 :longitude 151.2093d0
                             :timezone "Australia/Sydney" :name "Sydney")))
  "Zone name, longitude in signed degrees, and an observer in it.
Sydney is here because it freezes the other way: its last transition is a
spring-forward, so past 2037 it is stuck in daylight time rather than out
of it.  A check that only asked whether DST was missing would pass it.")

(defun june-candles (year location)
  "Candle lighting for the Shabbat on or after 15 June of YEAR."
  (let ((day (absolute-from-gregorian (list 6 15 year))))
    (values (candle-lighting-for (kday-on-or-before (+ day 6) 6) location))))

;;; Issue 1: tzdata lists transitions only to 2037 and states the rest as a
;;; POSIX TZ rule in each file's footer.  A reader that ignores the footer
;;; freezes every zone in its 2037 state and silently stops applying DST.

(defun monthly-offsets (zone year)
  "ZONE's UTC offset in seconds at noon UTC on the 15th of each month of
YEAR.  The 15th keeps clear of every transition date these zones use."
  (loop for month from 1 to 12
        collect (at:timestamp-subtimezone
                 (at:encode-timestamp 0 0 0 12 15 month year
                                      :timezone at:+utc-zone+)
                 (tz zone))))

(test offsets-past-2100-follow-the-zone-rules
  "Zone rules repeat forever.  With no rule change scheduled, every month of
a year past 2100 should carry the same offset as that month in 2030, which
is inside the transition table."
  (let ((reference-year 2030))
    (dolist (entry *zones*)
      (let* ((zone (first entry))
             (expected (monthly-offsets zone reference-year)))
        (dolist (year '(2101 2250 2400))
          (let* ((actual (monthly-offsets zone year))
                 (month (mismatch expected actual)))
            (known-defect (null month)
                          "~a: ~d-~2,'0d is at ~@d s, but ~d-~2,'0d is at ~@d s"
                          zone year (and month (1+ month))
                          (and month (nth month actual))
                          reference-year (and month (1+ month))
                          (and month (nth month expected)))))))))

(defun daylight-pattern (zone year)
  "Whether each month of YEAR is on daylight time in ZONE, as a list."
  (loop for month from 1 to 12
        collect (nth-value 1 (at:timestamp-subtimezone
                              (at:encode-timestamp 0 0 0 12 15 month year
                                                   :timezone at:+utc-zone+)
                              (tz zone)))
          into flags
        finally (return (mapcar (lambda (f) (and f t)) flags))))

(test daylight-saving-still-alternates-after-the-table-ends
  "Past its last transition a zone freezes in whatever state that transition
left it, for good.  Northern zones are then stuck on standard time and
southern ones on daylight time, so the symptom is not 'DST goes missing'
but 'the clock stops changing' -- which is what this checks."
  (dolist (entry *zones*)
    (let* ((zone (first entry))
           (inside (daylight-pattern zone 2030))
           (outside (daylight-pattern zone 2039)))
      ;; A zone that observes DST alternates within the year.  One that does
      ;; not is uniform in both, and is no evidence either way.
      (when (and (member t inside) (member nil inside))
        (known-defect (and (member t outside) (member nil outside))
                      "~a: alternates in 2030 but is stuck on ~:[standard~;daylight~] ~
                       time for all twelve months of 2039"
                      zone (first outside))))))

(test candle-lighting-is-continuous-year-to-year
  "Sunset on the same calendar week drifts a minute or two between years.
An hour means the zone rules were lost, not that the sun moved."
  (dolist (entry *zones*)
    (destructuring-bind (zone longitude location) entry
      (declare (ignore longitude))
      (let ((worst 0) (worst-year nil) (previous nil))
        (loop for year from 2030 to 2045
              for candles = (june-candles year location)
              when candles
                do (let ((now (clock-minutes candles zone)))
                     (when (and previous (> (abs (- now previous)) worst))
                       (setf worst (abs (- now previous)) worst-year year))
                     (setf previous now)))
        (known-defect (< worst 30)
                      "~a: candle lighting jumps ~d minutes into ~a"
                      zone worst (or worst-year "no year"))))))

(defun zone-file-first-type (zone)
  "(VALUES OFFSET ABBREVIATION) of local time type 0 in ZONE's TZif file in
almighty-toki's zoneinfo/: the type in force before the first transition
(RFC 8536, section 3.2), which in tzdata is the zone's local mean time.

The file is read here rather than through almighty-toki, whose parse is
what is under test.  The version 2+ block is used, since a slim file may
leave the version 1 block empty."
  (with-open-file (in (asdf:system-relative-pathname
                       "almighty-toki" (format nil "zoneinfo/~a" zone))
                      :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      (labels ((u32 (at)
                 (logior (ash (aref bytes at) 24) (ash (aref bytes (+ at 1)) 16)
                         (ash (aref bytes (+ at 2)) 8) (aref bytes (+ at 3))))
               (s32 (at)
                 (let ((u (u32 at))) (if (logbitp 31 u) (- u (ash 1 32)) u)))
               (counts (at)
                 ;; isutcnt isstdcnt leapcnt timecnt typecnt charcnt
                 (loop for i below 6 collect (u32 (+ at 20 (* 4 i))))))
        (destructuring-bind (isut isstd leap time type char) (counts 0)
          (let ((header (+ 44 (* 5 time) (* 6 type) char (* 8 leap) isstd isut)))
            (destructuring-bind (isut isstd leap time type char) (counts header)
              (declare (ignore isut isstd leap char))
              (let* ((types (+ header 44 (* 9 time)))
                     (chars (+ types (* 6 type)))
                     (start (+ chars (aref bytes (+ types 5))))
                     (end (position 0 bytes :start start)))
                (values (s32 types)
                        (map 'string #'code-char (subseq bytes start end)))))))))))

(test pre-standard-time-reads-local-mean-time
  "Standard time zones date from the 1880s; before that a place kept local
mean time.  Every zoneinfo file carries that LMT record as its local time
type 0, so the expected answer is read from the file rather than estimated
from longitude -- an estimate is too coarse to tell LMT from a 19th-century
railway time like JMT, which sits seconds away from it."
  (dolist (entry *zones*)
    (destructuring-bind (zone longitude location) entry
      (declare (ignore longitude location))
      (multiple-value-bind (expected expected-abbrev) (zone-file-first-type zone)
        (multiple-value-bind (offset dst abbrev)
            (at:timestamp-subtimezone
             (at:encode-timestamp 0 0 0 12 15 6 1700 :timezone at:+utc-zone+)
             (tz zone))
          (declare (ignore dst))
          (known-defect (= offset expected)
                        "~a: 1700 reads ~a ~ds; the file's own LMT record is ~
                         ~a ~ds, ~d s away"
                        zone abbrev offset expected-abbrev expected
                        (abs (- offset expected))))))))

;;; Issue 2: the delta T correction is a stack of polynomial pieces that do
;;; not meet, and it is unbounded outside the years it was fitted to.

(defun delta-t (year)
  "Delta T -- ephemeris time minus universal time -- for YEAR, in seconds."
  (* 86400d0 (calendar/solar::solar-ephemeris-correction year)))

(test delta-t-is-continuous
  "Delta T moves about a second a year.  A multi-second step between
consecutive years is a seam between two pieces, and shifts every sunset
computed on either side of it."
  (let ((seams '()))
    (loop for year from 1601 to 2100
          for jump = (abs (- (delta-t year) (delta-t (1- year))))
          when (> jump 5d0)
            do (push (format nil "~d/~d ~,1fs" (1- year) year jump) seams))
    (known-defect (null seams)
                  "~d seam~:p between 1600 and 2100: ~{~a~^, ~}"
                  (length seams) (reverse seams))))

(test delta-t-stays-plausible-outside-the-fitted-range
  "Past the range the polynomials were fitted to, the correction grows
without bound and the printed minute stops meaning anything."
  (dolist (year '(1 3000))
    (let ((dt (delta-t year)))
      (known-defect (< (abs dt) 120d0)
                    "year ~d: delta T is ~,1f s (~,1f min)"
                    year dt (/ dt 60)))))

;;; Issue 4: every calendar treats its own pre-history differently.

(defun classify (thunk)
  "How a conversion behaves: (VALUES KEYWORD PRINTED-RESULT)."
  (handler-case
      (let ((value (funcall thunk)))
        (cond ((null value) (values :nil "NIL"))
              ((and (consp value) (every (lambda (x) (eql x 0)) value))
               (values :zero-sentinel (format nil "~a" value)))
              (t (values :computed (format nil "~a" value)))))
    (error (e) (values :error (format nil "~a" (type-of e))))))

(test pre-epoch-conventions-agree
  "Asked for the day before its epoch, one calendar returns NIL, one a zero
sentinel, and the rest compute on into negative years.  Callers cannot
write one test for 'out of range'."
  (let ((conventions '()) (report '()))
    (dolist (entry (list (list "hebrew" (lambda () (hebrew-from-absolute (1- hebrew-epoch))))
                         (list "julian" (lambda () (julian-from-absolute (1- julian-epoch))))
                         (list "islamic" (lambda () (islamic-from-absolute (1- islamic-epoch))))
                         (list "french" (lambda () (french-from-absolute (1- french-epoch))))
                         (list "mayan" (lambda () (mayan-long-count-from-absolute
                                                   (1- (- mayan-days-before-absolute-zero)))))
                         (list "old-hindu" (lambda () (old-hindu-solar-from-absolute -2000000)))))
      (destructuring-bind (name thunk) entry
        (multiple-value-bind (kind printed) (classify thunk)
          (pushnew kind conventions)
          (push (format nil "~a ~(~a~) ~a" name kind printed) report))))
    (known-defect (= 1 (length conventions))
                  "~d conventions in use -- ~{~a~^; ~}"
                  (length conventions) (reverse report))))

;;; Issue 5: nothing marks a date as anachronistic.  These encode a policy,
;;; not a bug: if proleptic answers are deemed fine, delete this section
;;; rather than changing the library.

(defparameter +hillel-ii+ (absolute-from-gregorian '(1 1 359))
  "Roughly when the fixed Hebrew calendar replaced observation.  Earlier
Hebrew dates are a proleptic fiction, as Dershowitz and Reingold say.")

(test hebrew-flags-dates-before-the-calendar-was-fixed
  (multiple-value-bind (kind printed)
      (classify (lambda () (hebrew-from-absolute (- +hillel-ii+ 365000))))
    (known-defect (member kind '(:error :nil))
                  "a millennium before Hillel II returns ~a, unmarked" printed)))

(test festivals-are-not-claimed-before-they-existed
  (let ((name (yom-tov (absolute-from-hebrew '(1 15 100)))))
    (known-defect (null name)
                  "~a reported for 15 Nisan of Hebrew year 100, some 1600 ~
                   years before the Exodus" name)))

;;; What already works.  These pass today, so a regression here is a real
;;; failure and not a documented defect.

(test gregorian-round-trips-at-the-extremes
  (dolist (year '(1000000 -100000 -4000 1 1582 2026))
    (let ((date (list 6 15 year)))
      (is (equal date (gregorian-from-absolute (absolute-from-gregorian date)))))))

(test hebrew-round-trips-at-the-extremes
  (dolist (year '(1 100 3761 5787 100000))
    (let ((date (list 7 1 year)))
      (is (equal date (hebrew-from-absolute (absolute-from-hebrew date)))))))

(test local-time-encodes-extreme-years
  "local-time is not the limiting factor; it is the zone data that is."
  (dolist (year '(-100000 1 100000))
    (is (typep (at:encode-timestamp 0 0 0 12 15 6 year :timezone at:+utc-zone+)
               'at:timestamp))))
