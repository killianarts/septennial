(defpackage #:almighty-toki/predicates
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:resolve-tz-or-default)
  (:import-from #:almighty-toki/local-time
                #:now
                #:timestamp+
                #:timestamp-
                #:timestamp<
                #:timestamp>
                #:timestamp<=
                #:timestamp>=
                #:timestamp=
                #:timestamp/=
                #:timestamp-year
                #:timestamp-day-of-week
                #:with-decoded-timestamp
                #:days-in-month)
  (:export #:today?
           #:yesterday?
           #:tomorrow?
           #:past?
           #:future?
           #:leap-year?
           #:weekend?
           #:same-day?
           #:same-month?
           #:same-year?
           #:before?
           #:after?
           #:between?
           #:toki=
           #:not-same?
           #:toki/=
           #:same?
           #:toki<
           #:toki>
           #:toki<=
           #:same-or-before?
           #:toki>=
           #:same-or-after?))

(in-package #:almighty-toki/predicates)

(defun same-date-p (ts1 ts2 tz)
  "Return T if TS1 and TS2 fall on the same calendar date in timezone TZ."
  (with-decoded-timestamp (:day d1 :month m1 :year y1 :timezone tz) ts1
    (with-decoded-timestamp (:day d2 :month m2 :year y2 :timezone tz) ts2
      (and (= y1 y2) (= m1 m2) (= d1 d2)))))

(defun today? (ts &key timezone)
  "Return T if TS falls on today's date."
  (same-date-p ts (now) (resolve-tz-or-default timezone)))

(defun yesterday? (ts &key timezone)
  "Return T if TS falls on yesterday's date."
  (let ((tz (resolve-tz-or-default timezone)))
    (same-date-p ts (timestamp- (now) 1 :day tz) tz)))

(defun tomorrow? (ts &key timezone)
  "Return T if TS falls on tomorrow's date."
  (let ((tz (resolve-tz-or-default timezone)))
    (same-date-p ts (timestamp+ (now) 1 :day tz) tz)))

(defun past? (ts)
  "Return T if TS is before now."
  (timestamp< ts (now)))

(defun future? (ts)
  "Return T if TS is after now."
  (timestamp> ts (now)))

(defun leap-year? (thing &key timezone)
  "Return T if THING (integer year or timestamp) represents a leap year."
  (let ((year (etypecase thing
                (integer thing)
                (almighty-toki/local-time:timestamp
                 (timestamp-year thing :timezone (resolve-tz-or-default timezone))))))
    (= (days-in-month 2 year) 29)))

(defun weekend? (ts &key timezone)
  "Return T if TS falls on a Saturday or Sunday."
  (let ((dow (timestamp-day-of-week ts :timezone (resolve-tz-or-default timezone))))
    (or (= dow 0) (= dow 6))))  ; almighty-toki/local-time: 0=Sunday, 6=Saturday

(defun same-day? (ts1 ts2 &key timezone)
  "Return T if TS1 and TS2 fall on the same calendar date."
  (same-date-p ts1 ts2 (resolve-tz-or-default timezone)))

(defun same-month? (ts1 ts2 &key timezone)
  "Return T if TS1 and TS2 are in the same month and year."
  (let ((tz (resolve-tz-or-default timezone)))
    (with-decoded-timestamp (:month m1 :year y1 :timezone tz) ts1
      (with-decoded-timestamp (:month m2 :year y2 :timezone tz) ts2
        (and (= y1 y2) (= m1 m2))))))

(defun same-year? (ts1 ts2 &key timezone)
  "Return T if TS1 and TS2 are in the same year."
  (let ((tz (resolve-tz-or-default timezone)))
    (= (timestamp-year ts1 :timezone tz) (timestamp-year ts2 :timezone tz))))

(defun before? (ts1 ts2)
  "Return T if TS1 is strictly before TS2."
  (timestamp< ts1 ts2))

(defun after? (ts1 ts2)
  "Return T if TS1 is strictly after TS2."
  (timestamp> ts1 ts2))

(defun between? (ts start end)
  "Return T if TS is between START and END, inclusive on both ends."
  (and (timestamp<= start ts)
       (timestamp<= ts end)))

;;; --- toki comparison operators ---

(defun same? (ts1 ts2)
  "Return T if TS1 and TS2 represent the same instant. Equivalent to toki=."
  (timestamp= ts1 ts2))

(setf (fdefinition 'toki=) #'same?)

(defun not-same? (ts1 ts2)
  "Return T if TS1 and TS2 do not represent the same instant. Equivalent to toki/=."
  (timestamp/= ts1 ts2))

(setf (fdefinition 'toki/=) #'not-same?)

(setf (fdefinition 'toki<) #'before?)

(setf (fdefinition 'toki>) #'after?)

(defun same-or-before? (ts1 ts2)
  "Return T if TS1 is before or at the same instant as TS2. Equivalent to toki<=."
  (timestamp<= ts1 ts2))

(setf (fdefinition 'toki<=) #'same-or-before?)

(defun same-or-after? (ts1 ts2)
  "Return T if TS1 is after or at the same instant as TS2. Equivalent to toki>=."
  (timestamp>= ts1 ts2))

(setf (fdefinition 'toki>=) #'same-or-after?)
