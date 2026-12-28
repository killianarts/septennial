(defpackage #:almighty-toki/arithmetic
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:ensure-toki
                #:resolve-tz-or-default)
  (:import-from #:almighty-toki/local-time
                #:timestamp+
                #:clone-timestamp
                #:with-decoded-timestamp
                #:encode-timestamp
                #:days-in-month)
  (:export #:add
           #:subtract
           #:set-timestamp))

(in-package #:almighty-toki/arithmetic)

(defun add (ts &key (years 0) (months 0) (weeks 0) (days 0)
                    (hours 0) (minutes 0) (seconds 0) (nanoseconds 0)
                    timezone)
  "Add calendar-aware offsets to a timestamp. Returns a new toki."
  (let ((tz (resolve-tz-or-default timezone))
        (result (clone-timestamp ts)))
    (loop for (amount . unit) in (list (cons years :year)
                                       (cons months :month)
                                       (cons (+ (* weeks 7) days) :day)
                                       (cons hours :hour)
                                       (cons minutes :minute)
                                       (cons seconds :sec)
                                       (cons nanoseconds :nsec))
          unless (zerop amount)
            do (setf result (timestamp+ result amount unit tz)))
    (ensure-toki result)))

(defun subtract (ts &key (years 0) (months 0) (weeks 0) (days 0)
                         (hours 0) (minutes 0) (seconds 0) (nanoseconds 0)
                         timezone)
  "Subtract calendar-aware offsets from a timestamp. Returns a new toki."
  (add ts :years (- years) :months (- months) :weeks (- weeks)
       :days (- days) :hours (- hours) :minutes (- minutes)
       :seconds (- seconds) :nanoseconds (- nanoseconds)
       :timezone timezone))

(defun set-timestamp (ts &key year month day hour minute second nsec timezone)
  "Return a new toki with specified fields replaced. Unspecified or NIL fields are preserved."
  (let ((tz (resolve-tz-or-default timezone)))
    (with-decoded-timestamp (:nsec cur-nsec :sec cur-sec :minute cur-min
                             :hour cur-hour :day cur-day :month cur-month
                             :year cur-year :timezone tz)
        ts
      (let* ((y (or year cur-year))
             (m (or month cur-month))
             (d (or day (min cur-day (days-in-month m y)))))
        (ensure-toki
         (encode-timestamp (or nsec cur-nsec)
                           (or second cur-sec)
                           (or minute cur-min)
                           (or hour cur-hour)
                           d m y :timezone tz))))))
