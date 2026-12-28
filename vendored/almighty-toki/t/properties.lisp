(defpackage #:almighty-toki/t/properties
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/properties)

;;; --- accessors ---

(define-test accessors-basic ()
  (let ((ts (at:toki 2026 3 15 :hour 14 :minute 30 :second 45)))
    (assert-eql 2026 (at:year ts))
    (assert-eql 3 (at:month ts))
    (assert-eql 15 (at:day ts))
    (assert-eql 14 (at:hour ts))
    (assert-eql 30 (at:minute ts))
    (assert-eql 45 (at:sec ts))
    (assert-eql 6 (at:day-of-week ts))   ; Sunday = 6 (ISO)
    (assert-eql 0 (at:millisecond ts))
    (assert-eql 0 (at:microsecond ts))))

(define-test accessors-with-timezone ()
  ;; 22:00 UTC on March 15 = 07:00 JST on March 16 (Monday)
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 3 16 :hour 7)))
      (assert-eql 16 (at:day ts))
      (assert-eql 7 (at:hour ts))
      (assert-eql 0 (at:day-of-week ts)))))  ; Monday = 0 (ISO)

;;; --- day-name ---

(define-test day-name-basic ()
  (assert-string= "Sunday" (at:day-name (at:toki 2026 3 15)))
  (assert-string= "Monday" (at:day-name (at:toki 2026 3 16)))
  (assert-string= "Saturday" (at:day-name (at:toki 2026 3 14))))

;;; --- quarter ---

(define-test quarter-boundaries ()
  (assert-eql 1 (at:quarter (at:toki 2025 1 15)))
  (assert-eql 1 (at:quarter (at:toki 2025 3 31)))
  (assert-eql 2 (at:quarter (at:toki 2025 4 1)))
  (assert-eql 2 (at:quarter (at:toki 2025 6 30)))
  (assert-eql 3 (at:quarter (at:toki 2025 7 1)))
  (assert-eql 3 (at:quarter (at:toki 2025 9 30)))
  (assert-eql 4 (at:quarter (at:toki 2025 10 1)))
  (assert-eql 4 (at:quarter (at:toki 2025 12 31))))

;;; --- day-of-year ---

(define-test day-of-year-jan-1 ()
  (assert-eql 1 (at:day-of-year (at:toki 2025 1 1))))

(define-test day-of-year-dec-31-leap ()
  (assert-eql 366 (at:day-of-year (at:toki 2024 12 31))))

(define-test day-of-year-dec-31-non-leap ()
  (assert-eql 365 (at:day-of-year (at:toki 2025 12 31))))

;;; --- week-of-month / week-of-year ---

(define-test week-of-month-spot-check ()
  ;; March 1 2025 is Saturday
  (let ((wom (at:week-of-month (at:toki 2025 3 1))))
    (assert-true (integerp wom))
    (assert-true (<= 1 wom 6))))

(define-test week-of-year-spot-check ()
  (let ((woy (at:week-of-year (at:toki 2025 3 13))))
    (assert-true (integerp woy))
    (assert-true (<= 1 woy 53))))

(define-test week-of-year-iso-boundaries ()
  ;; Jan 1 following 53-week ISO years (2015, 2020, 2026)
  (assert-eql 53 (at:week-of-year (at:toki 2016 1 1)))
  (assert-eql 53 (at:week-of-year (at:toki 2021 1 1)))
  (assert-eql 53 (at:week-of-year (at:toki 2027 1 1)))
  (assert-eql 53 (at:week-of-year (at:toki 2020 12 31)))
  ;; Years where late December belongs to week 1 of next year
  (assert-eql 1 (at:week-of-year (at:toki 2024 12 31)))
  (assert-eql 1 (at:week-of-year (at:toki 2025 12 29)))
  ;; Jan 1 following a 52-week ISO year
  (assert-eql 52 (at:week-of-year (at:toki 2022 1 1))))

;;; --- days-in-month-of ---

(define-test days-in-month-of-all-months ()
  (let ((expected '(31 28 31 30 31 30 31 31 30 31 30 31)))
    (loop for month from 1 to 12
          for exp in expected
          do (assert-eql exp (at:days-in-month-of (at:toki 2025 month 1))))))

(define-test days-in-month-of-feb-leap ()
  (assert-eql 29 (at:days-in-month-of (at:toki 2024 2 15))))

;;; --- age ---

(define-test age-on-birthday ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    (assert-eql 35 (at:age (at:toki 1990 3 13)))))

(define-test age-before-birthday ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    ;; Birthday is March 14, hasn't happened yet
    (assert-eql 34 (at:age (at:toki 1990 3 14)))))

;;; --- offset-seconds ---

(define-test offset-seconds-utc ()
  (assert-eql 0 (at:offset-seconds (at:toki 2025 3 13) :timezone "UTC")))

(define-test offset-seconds-tokyo ()
  (assert-eql 32400 (at:offset-seconds (at:toki 2025 3 13) :timezone "Asia/Tokyo")))

;;; --- dst? ---

(define-test dst?-ny-july ()
  (assert-true (at:dst? (at:toki 2025 7 15) :timezone "America/New_York")))

(define-test dst?-ny-january ()
  (assert-false (at:dst? (at:toki 2025 1 15) :timezone "America/New_York")))

(define-test dst?-tokyo ()
  ;; Tokyo never has DST
  (assert-false (at:dst? (at:toki 2025 7 15) :timezone "Asia/Tokyo")))

;;; --- average ---

(define-test average-midpoint ()
  (let ((result (at:average (at:toki 2025 3 10) (at:toki 2025 3 20))))
    (assert-eql 15 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))))

(define-test average-same-timestamp ()
  (let* ((ts (at:toki 2025 3 13))
         (result (at:average ts ts)))
    (assert-true (almighty-toki/local-time:timestamp= ts result))))

(define-test average-with-time ()
  (let ((result (at:average (at:toki 2025 3 13 :hour 10)
                            (at:toki 2025 3 13 :hour 14))))
    (assert-eql 12 (almighty-toki/local-time:timestamp-hour result))))

(define-test average-nanoseconds-and-pre-1970 ()
  ;; Odd second difference yields 500_000_000 nsec
  (let ((mid (at:average (at:toki 2025 1 1 :second 0)
                         (at:toki 2025 1 1 :second 1))))
    (assert-eql 0 (at:sec mid))
    (assert-eql 500000000 (almighty-toki/local-time:nsec-of mid)))
  ;; Pre-1970 midpoint floors instead of truncating toward zero
  (let ((mid (at:average (at:toki 1969 12 31 :hour 23 :minute 59 :second 58)
                         (at:toki 1969 12 31 :hour 23 :minute 59 :second 59))))
    (assert-string= "1969-12-31 23:59:58" (at:to-datetime mid))
    (assert-eql 500000000 (almighty-toki/local-time:nsec-of mid))))

;;; --- century / decade / millennium ---

(define-test century-basic ()
  (assert-eql 21 (at:century (at:toki 2026 3 15)))
  (assert-eql 20 (at:century (at:toki 1999 12 31)))
  (assert-eql 1 (at:century (at:toki 100 1 1))))

(define-test decade-basic ()
  (assert-eql 202 (at:decade (at:toki 2026 3 15)))
  (assert-eql 199 (at:decade (at:toki 1999 12 31))))

(define-test millennium-basic ()
  (assert-eql 3 (at:millennium (at:toki 2026 3 15)))
  (assert-eql 2 (at:millennium (at:toki 1999 12 31))))

;;; --- to-unix / to-universal ---

(define-test to-unix-epoch ()
  (assert-eql 0 (at:to-unix (at:toki 1970 1 1))))

(define-test to-unix-known-value ()
  (let ((unix (at:to-unix (at:toki 2026 3 15))))
    (assert-true (integerp unix))
    (assert-true (> unix 0))))

(define-test to-universal-known-value ()
  (let ((ut (at:to-universal (at:toki 2026 3 15))))
    (assert-true (integerp ut))
    ;; Universal time epoch is 1900, so this should be larger than unix time
    (assert-true (> ut (at:to-unix (at:toki 2026 3 15))))))

;;; --- earliest / latest ---

(define-test earliest-basic ()
  (let* ((jan (at:toki 2026 1 1))
         (mar (at:toki 2026 3 15))
         (dec (at:toki 2026 12 31))
         (result (at:earliest jan mar dec)))
    (assert-true (almighty-toki/local-time:timestamp= jan result))
    (assert-true (typep result 'at:toki))))

(define-test latest-basic ()
  (let* ((jan (at:toki 2026 1 1))
         (mar (at:toki 2026 3 15))
         (dec (at:toki 2026 12 31))
         (result (at:latest jan mar dec)))
    (assert-true (almighty-toki/local-time:timestamp= dec result))
    (assert-true (typep result 'at:toki))))

(define-test earliest-single ()
  (let* ((ts (at:toki 2026 3 15))
         (result (at:earliest ts)))
    (assert-true (almighty-toki/local-time:timestamp= ts result))))

(define-test latest-single ()
  (let* ((ts (at:toki 2026 3 15))
         (result (at:latest ts)))
    (assert-true (almighty-toki/local-time:timestamp= ts result))))
