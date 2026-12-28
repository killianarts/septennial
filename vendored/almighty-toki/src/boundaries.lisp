(defpackage #:almighty-toki/boundaries
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:ensure-toki
                #:resolve-tz-or-default)
  (:import-from #:almighty-toki/local-time
                #:timestamp+
                #:timestamp-
                #:timestamp<=
                #:timestamp>=
                #:timestamp-day-of-week
                #:timestamp-minimize-part
                #:timestamp-maximize-part
                #:adjust-timestamp)
  (:export #:start-of
           #:end-of
           #:next-weekday
           #:previous-weekday
           #:first-of
           #:last-of
           #:nth-of
           #:nth-weekday))

(in-package #:almighty-toki/boundaries)

;;; Day-of-week mapping
;;; almighty-toki/local-time: 0=Sunday, 1=Monday, ..., 6=Saturday
;;; ISO (our convention): 0=Monday, 1=Tuesday, ..., 6=Sunday

(defun lt-dow-to-iso (lt-dow)
  "Convert local-time day-of-week (0=Sun) to ISO (0=Mon)."
  (mod (1- lt-dow) 7))

(defvar +weekday-keywords+
  '(:monday :tuesday :wednesday :thursday :friday :saturday :sunday))

(defun weekday-keyword-to-iso (keyword)
  "Convert a weekday keyword to ISO index (0=Monday)."
  (or (position keyword +weekday-keywords+)
      (error "Unknown weekday keyword: ~A" keyword)))

(defun unit-to-lt-part (unit)
  (ecase unit
    (:minute :sec)
    (:hour :min)
    (:day :hour)
    (:month :day)
    (:year :month)))

;;; --- start-of / end-of ---

(defun start-of (ts unit &key timezone)
  "Return the start of the time period UNIT containing TS."
  (let ((tz (resolve-tz-or-default timezone)))
    (ensure-toki
     (if (eq unit :week)
         (let ((days-back (lt-dow-to-iso (timestamp-day-of-week ts :timezone tz))))
           (timestamp-minimize-part (timestamp- ts days-back :day tz) :hour :timezone tz))
         (timestamp-minimize-part ts (unit-to-lt-part unit) :timezone tz)))))

(defun end-of (ts unit &key timezone)
  "Return the end of the time period UNIT containing TS."
  (let ((tz (resolve-tz-or-default timezone)))
    (ensure-toki
     (if (eq unit :week)
         (let ((days-forward (- 6 (lt-dow-to-iso (timestamp-day-of-week ts :timezone tz)))))
           (timestamp-maximize-part (timestamp+ ts days-forward :day tz) :hour :timezone tz))
         (timestamp-maximize-part ts (unit-to-lt-part unit) :timezone tz)))))

;;; --- next-weekday / previous-weekday ---

(defun shift-weekday (ts weekday direction &key keep-time timezone)
  (let* ((tz (resolve-tz-or-default timezone))
         (current-iso (lt-dow-to-iso (timestamp-day-of-week ts :timezone tz)))
         (target-iso (weekday-keyword-to-iso weekday))
         (diff (mod (* direction (- target-iso current-iso)) 7))
         (days (* direction (if (zerop diff) 7 diff)))
         (shifted (timestamp+ ts days :day tz)))
    (if keep-time
        (ensure-toki shifted)
        (start-of shifted :day :timezone tz))))

(defun next-weekday (ts weekday &key keep-time timezone)
  "Return the next occurrence of WEEKDAY after TS.
If WEEKDAY is the same as TS's weekday, returns next week.
WEEKDAY is a keyword like :monday, :friday, etc.
When KEEP-TIME is T, preserves the original time; otherwise resets to midnight."
  (shift-weekday ts weekday 1 :keep-time keep-time :timezone timezone))

(defun previous-weekday (ts weekday &key keep-time timezone)
  "Return the previous occurrence of WEEKDAY before TS.
If WEEKDAY is the same as TS's weekday, returns previous week."
  (shift-weekday ts weekday -1 :keep-time keep-time :timezone timezone))

;;; --- first-of / last-of / nth-of ---

(defun first-of (ts unit &key timezone)
  "Return the first day of the UNIT period containing TS, at midnight."
  (ecase unit
    ((:week :month :year)
     (start-of ts unit :timezone timezone))))

(defun last-of (ts unit &key timezone)
  "Return the last day of the UNIT period containing TS, at midnight."
  (ecase unit
    ((:week :month :year)
     (start-of (end-of ts unit :timezone timezone) :day :timezone timezone))))

(defun nth-of (ts unit n &key timezone)
  "Return the Nth day of the UNIT period containing TS."
  (let ((tz (resolve-tz-or-default timezone)))
    (ecase unit
      (:month
       (ensure-toki
        (adjust-timestamp (start-of ts :day :timezone tz)
          (:timezone tz)
          (:set :day-of-month n))))
      (:year
       (ensure-toki (timestamp+ (start-of ts :year :timezone tz) (1- n) :day tz))))))

;;; --- nth-weekday ---

(defun nth-weekday (n weekday ts &key (unit :month) timezone)
  "Find the Nth occurrence of WEEKDAY in the month (or year) of TS.
N can be negative: -1 means last, -2 means second-to-last, etc."
  (when (zerop n)
    (error "nth-weekday: N must be a non-zero integer"))
  (let* ((tz (resolve-tz-or-default timezone))
         (period-start (start-of ts unit :timezone tz))
         (period-end (end-of ts unit :timezone tz))
         (target-iso (weekday-keyword-to-iso weekday)))
    (if (plusp n)
        (let* ((start-iso (lt-dow-to-iso (timestamp-day-of-week period-start :timezone tz)))
               (offset (+ (mod (- target-iso start-iso) 7) (* 7 (1- n))))
               (candidate (timestamp+ period-start offset :day tz)))
          (if (timestamp<= candidate period-end)
              (ensure-toki candidate)
              (error "Fewer than ~D ~As found in the ~A" n weekday unit)))
        (let* ((last-day (last-of ts unit :timezone tz))
               (last-iso (lt-dow-to-iso (timestamp-day-of-week last-day :timezone tz)))
               (offset (+ (mod (- last-iso target-iso) 7) (* 7 (1- (abs n)))))
               (candidate (timestamp- last-day offset :day tz)))
          (if (timestamp>= candidate period-start)
              (ensure-toki candidate)
              (error "Fewer than ~D ~As found from end in the ~A" (abs n) weekday unit))))))
