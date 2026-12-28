(defpackage #:almighty-toki/t/arithmetic
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/arithmetic)

;;; --- add ---

(define-test add-days ()
  (let ((result (at:add (at:toki 2025 3 13 :hour 14 :minute 30) :days 5)))
    (assert-eql 18 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour result))))

(define-test add-hours ()
  (let ((result (at:add (at:toki 2025 3 13 :hour 14 :minute 30) :hours 3)))
    (assert-eql 17 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 30 (almighty-toki/local-time:timestamp-minute result))))

(define-test add-months ()
  (let ((result (at:add (at:toki 2025 3 13 :hour 14) :months 1)))
    (assert-eql 4 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 13 (almighty-toki/local-time:timestamp-day result))))

(define-test add-years ()
  (let ((result (at:add (at:toki 2025 3 13) :years 2)))
    (assert-eql 2027 (almighty-toki/local-time:timestamp-year result))))

(define-test add-weeks ()
  (let ((result (at:add (at:toki 2025 3 13) :weeks 2)))
    (assert-eql 27 (almighty-toki/local-time:timestamp-day result))))

(define-test add-multiple-units ()
  (let ((result (at:add (at:toki 2025 3 13) :years 1 :months 2 :days 5)))
    (assert-eql 2026 (almighty-toki/local-time:timestamp-year result))
    (assert-eql 5 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 18 (almighty-toki/local-time:timestamp-day result))))

(define-test add-month-overflow ()
  ;; Jan 31 + 1 month should give Feb 28 (not March 3)
  (let ((result (at:add (at:toki 2025 1 31) :months 1)))
    (assert-eql 2 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test add-crossing-year-boundary ()
  (let ((result (at:add (at:toki 2025 11 15) :months 3)))
    (assert-eql 2026 (almighty-toki/local-time:timestamp-year result))
    (assert-eql 2 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 15 (almighty-toki/local-time:timestamp-day result))))

(define-test add-zero-is-noop ()
  (let* ((original (at:toki 2025 3 13 :hour 14))
         (result (at:add original :days 0)))
    (assert-true (almighty-toki/local-time:timestamp= original result))))

(define-test add-immutability ()
  (let* ((original (at:toki 2025 3 13))
         (modified (at:add original :days 5)))
    (declare (ignore modified))
    (assert-true (almighty-toki/local-time:timestamp= original (at:toki 2025 3 13)))))

(define-test add-returns-toki-type ()
  (assert-eql 'at:toki (type-of (at:add (at:toki 2025 3 13) :days 1))))

(define-test add-negative-equals-subtract ()
  (let* ((ts (at:toki 2025 3 13))
         (added (at:add ts :days -5))
         (subtracted (at:subtract ts :days 5)))
    (assert-true (almighty-toki/local-time:timestamp= added subtracted))))

;;; --- subtract ---

(define-test subtract-basic ()
  (let ((result (at:subtract (at:toki 2025 3 13 :hour 14) :days 5)))
    (assert-eql 8 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour result))))

(define-test subtract-crossing-boundary ()
  ;; Mar 1 - 1 day = Feb 28
  (let ((result (at:subtract (at:toki 2025 3 1) :days 1)))
    (assert-eql 2 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test subtract-year-boundary ()
  ;; Jan 1 - 1 day = Dec 31 previous year
  (let ((result (at:subtract (at:toki 2025 1 1) :days 1)))
    (assert-eql 2024 (almighty-toki/local-time:timestamp-year result))
    (assert-eql 12 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day result))))

(define-test subtract-month-overflow ()
  ;; Mar 31 - 1 month = Feb 28
  (let ((result (at:subtract (at:toki 2025 3 31) :months 1)))
    (assert-eql 2 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test subtract-returns-toki-type ()
  (assert-eql 'at:toki (type-of (at:subtract (at:toki 2025 3 13) :days 1))))

;;; --- set-timestamp ---

(define-test set-timestamp-hour ()
  (let ((result (at:set-timestamp (at:toki 2025 3 13 :hour 14 :minute 30 :second 45)
                                  :hour 9)))
    (assert-eql 9 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 30 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 45 (almighty-toki/local-time:timestamp-second result))))

(define-test set-timestamp-multiple-fields ()
  (let ((result (at:set-timestamp (at:toki 2025 3 13 :hour 14 :minute 30 :second 45)
                                  :hour 9 :minute 0)))
    (assert-eql 9 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 45 (almighty-toki/local-time:timestamp-second result))))

(define-test set-timestamp-year ()
  (let ((result (at:set-timestamp (at:toki 2025 3 13) :year 2030)))
    (assert-eql 2030 (almighty-toki/local-time:timestamp-year result))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 13 (almighty-toki/local-time:timestamp-day result))))

(define-test set-timestamp-month-overflow-clamping ()
  ;; Setting month to 2 on day 31 should clamp to 28
  (let ((result (at:set-timestamp (at:toki 2025 1 31) :month 2)))
    (assert-eql 2 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test set-timestamp-preserves-unspecified ()
  (let* ((original (at:toki 2025 3 13 :hour 14 :minute 30 :second 45))
         (result (at:set-timestamp original :day 1)))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 30 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 45 (almighty-toki/local-time:timestamp-second result))))

(define-test set-timestamp-returns-toki-type ()
  (assert-eql 'at:toki
              (type-of (at:set-timestamp (at:toki 2025 3 13) :hour 9))))

(define-test set-timestamp-runtime-nil-and-funcall ()
  (let ((h nil)
        (ts (at:toki 2025 3 13 :hour 14 :minute 30)))
    (assert-eql 14 (at:hour (at:set-timestamp ts :hour h :minute 15)))
    (assert-eql 15 (at:minute (at:set-timestamp ts :hour h :minute 15)))
    (assert-eql 9 (at:hour (funcall #'at:set-timestamp ts :hour 9)))))

(define-test add-and-subtract-nanoseconds-and-timezone ()
  (let ((ts (at:add (at:toki 2025 3 13) :nanoseconds 250000)))
    (assert-eql 250000 (almighty-toki/local-time:nsec-of ts))
    (assert-eql 0 (almighty-toki/local-time:nsec-of (at:subtract ts :nanoseconds 250000))))
  (at:with-timezone ("UTC")
    (let ((ts (at:toki 2025 3 8 :hour 14 :timezone "America/New_York")))
      (assert-string= "2025-03-09 14:00:00"
                      (at:to-datetime (at:add ts :days 1 :timezone "America/New_York")
                                      :timezone "America/New_York"))
      (assert-string= "2025-03-08 14:00:00"
                      (at:to-datetime
                       (at:subtract (at:add ts :days 1 :timezone "America/New_York")
                                    :days 1 :timezone "America/New_York")
                       :timezone "America/New_York")))))
