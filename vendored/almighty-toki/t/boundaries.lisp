(defpackage #:almighty-toki/t/boundaries
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/boundaries)

;;; --- start-of ---

(define-test start-of-day ()
  (let ((result (at:start-of (at:toki 2025 3 13 :hour 14 :minute 30 :second 45)
                             :day)))
    (assert-eql 13 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-second result))))

(define-test start-of-hour ()
  (let ((result (at:start-of (at:toki 2025 3 13 :hour 14 :minute 30 :second 45)
                             :hour)))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-second result))))

(define-test start-of-minute ()
  (let ((result (at:start-of (at:toki 2025 3 13 :hour 14 :minute 30 :second 45)
                             :minute)))
    (assert-eql 30 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-second result))))

(define-test start-of-week ()
  ;; March 13 2025 is Thursday, start of week = Monday March 10
  (let ((result (at:start-of (at:toki 2025 3 13 :hour 14) :week)))
    (assert-eql 10 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))))

(define-test start-of-month ()
  (let ((result (at:start-of (at:toki 2025 3 13 :hour 14) :month)))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))))

(define-test start-of-year ()
  (let ((result (at:start-of (at:toki 2025 3 13) :year)))
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year result))
    (assert-eql 1 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))))

(define-test start-of-idempotent ()
  ;; start-of on something already at start should be the same
  (let* ((ts (at:toki 2025 3 1))
         (result (at:start-of ts :month)))
    (assert-true (almighty-toki/local-time:timestamp= ts result))))

;;; --- end-of ---

(define-test end-of-day ()
  (let ((result (at:end-of (at:toki 2025 3 13 :hour 14) :day)))
    (assert-eql 13 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 23 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 59 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 59 (almighty-toki/local-time:timestamp-second result))))

(define-test end-of-hour ()
  (let ((result (at:end-of (at:toki 2025 3 13 :hour 14 :minute 30) :hour)))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 59 (almighty-toki/local-time:timestamp-minute result))
    (assert-eql 59 (almighty-toki/local-time:timestamp-second result))))

(define-test end-of-week ()
  ;; March 13 is Thursday, end of week = Sunday March 16
  (let ((result (at:end-of (at:toki 2025 3 13) :week)))
    (assert-eql 16 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 23 (almighty-toki/local-time:timestamp-hour result))))

(define-test end-of-month-31 ()
  (let ((result (at:end-of (at:toki 2025 3 13) :month)))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 23 (almighty-toki/local-time:timestamp-hour result))))

(define-test end-of-month-feb-non-leap ()
  (let ((result (at:end-of (at:toki 2025 2 15) :month)))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test end-of-month-feb-leap ()
  (let ((result (at:end-of (at:toki 2024 2 15) :month)))
    (assert-eql 29 (almighty-toki/local-time:timestamp-day result))))

(define-test end-of-year ()
  (let ((result (at:end-of (at:toki 2025 3 13) :year)))
    (assert-eql 12 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 23 (almighty-toki/local-time:timestamp-hour result))))

;;; --- next-weekday / previous-weekday ---

(define-test next-weekday-basic ()
  ;; March 13 is Thursday, next Friday = March 14
  (let ((result (at:next-weekday (at:toki 2025 3 13 :hour 14) :friday)))
    (assert-eql 14 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))))

(define-test next-weekday-same-day-goes-next-week ()
  ;; March 13 is Thursday, next Thursday = March 20
  (let ((result (at:next-weekday (at:toki 2025 3 13) :thursday)))
    (assert-eql 20 (almighty-toki/local-time:timestamp-day result))))

(define-test next-weekday-keep-time ()
  (let ((result (at:next-weekday (at:toki 2025 3 13 :hour 14 :minute 30)
                                 :friday :keep-time t)))
    (assert-eql 14 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour result))
    (assert-eql 30 (almighty-toki/local-time:timestamp-minute result))))

(define-test next-weekday-cross-month ()
  (let ((result (at:next-weekday (at:toki 2025 3 29) :monday)))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month result))))

(define-test previous-weekday-basic ()
  ;; March 13 is Thursday, previous Wednesday = March 12
  (let ((result (at:previous-weekday (at:toki 2025 3 13) :wednesday)))
    (assert-eql 12 (almighty-toki/local-time:timestamp-day result))))

(define-test previous-weekday-same-day-goes-prev-week ()
  ;; March 13 is Thursday, previous Thursday = March 6
  (let ((result (at:previous-weekday (at:toki 2025 3 13) :thursday)))
    (assert-eql 6 (almighty-toki/local-time:timestamp-day result))))

;;; --- first-of / last-of ---

(define-test first-of-month ()
  (let ((result (at:first-of (at:toki 2025 3 13 :hour 14) :month)))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour result))))

(define-test first-of-year ()
  (let ((result (at:first-of (at:toki 2025 3 13) :year)))
    (assert-eql 1 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day result))))

(define-test last-of-month ()
  (let ((result (at:last-of (at:toki 2025 3 13) :month)))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day result))))

(define-test last-of-feb-leap ()
  (let ((result (at:last-of (at:toki 2024 2 15) :month)))
    (assert-eql 29 (almighty-toki/local-time:timestamp-day result))))

(define-test last-of-feb-non-leap ()
  (let ((result (at:last-of (at:toki 2025 2 15) :month)))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test last-of-year ()
  (let ((result (at:last-of (at:toki 2025 3 13) :year)))
    (assert-eql 12 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day result))))

;;; --- nth-of ---

(define-test nth-of-month-day-15 ()
  (let ((result (at:nth-of (at:toki 2025 3 13) :month 15)))
    (assert-eql 15 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month result))))

(define-test nth-of-year-day-60 ()
  ;; 60th day of 2025 is March 1
  (let ((result (at:nth-of (at:toki 2025 3 13) :year 60)))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day result))))

;;; --- nth-weekday ---

(define-test nth-weekday-1st-friday ()
  ;; 1st Friday of March 2025 = March 7
  (let ((result (at:nth-weekday 1 :friday (at:toki 2025 3))))
    (assert-eql 7 (almighty-toki/local-time:timestamp-day result))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month result))))

(define-test nth-weekday-3rd-monday ()
  ;; 3rd Monday of March 2025 = March 17
  (let ((result (at:nth-weekday 3 :monday (at:toki 2025 3))))
    (assert-eql 17 (almighty-toki/local-time:timestamp-day result))))

(define-test nth-weekday-last-friday ()
  ;; Last Friday of March 2025 = March 28
  (let ((result (at:nth-weekday -1 :friday (at:toki 2025 3))))
    (assert-eql 28 (almighty-toki/local-time:timestamp-day result))))

(define-test nth-weekday-returns-toki-type ()
  (assert-eql 'at:toki
              (type-of (at:nth-weekday 1 :friday (at:toki 2025 3)))))

(define-test nth-weekday-zero-signals-error ()
  (assert-error 'error (at:nth-weekday 0 :monday (at:toki 2025 3 1))))

;;; --- DST regression tests with explicit :timezone ---

(define-test boundaries-dst-explicit-timezone ()
  (at:with-timezone ("UTC")
    ;; Fall-back Sunday evening in NY: start of week must be Monday Oct 27 00:00
    (let ((ts (at:toki 2025 11 2 :hour 23 :timezone "America/New_York")))
      (assert-string= "2025-10-27 00:00:00"
                      (at:to-datetime (at:start-of ts :week :timezone "America/New_York")
                                      :timezone "America/New_York")))
    ;; next-weekday :keep-time t across spring-forward preserves wall-clock hour
    (let ((ts (at:toki 2025 3 8 :hour 14 :timezone "America/New_York")))
      (assert-string= "2025-03-09 14:00:00"
                      (at:to-datetime
                       (at:next-weekday ts :sunday :keep-time t :timezone "America/New_York")
                       :timezone "America/New_York")))
    ;; nth-of :year across spring-forward stays at midnight
    (let ((ts (at:toki 2025 3 1 :timezone "America/New_York")))
      (assert-string= "2025-03-11 00:00:00"
                      (at:to-datetime (at:nth-of ts :year 70 :timezone "America/New_York")
                                      :timezone "America/New_York")))
    ;; nth-weekday positive across spring-forward stays at midnight
    (let ((ts (at:toki 2025 3 1 :timezone "America/New_York")))
      (assert-string= "2025-03-16 00:00:00"
                      (at:to-datetime (at:nth-weekday 3 :sunday ts :timezone "America/New_York")
                                      :timezone "America/New_York")))
    ;; nth-weekday negative across fall-back stays at midnight
    (let ((ts (at:toki 2025 11 15 :timezone "America/New_York")))
      (assert-string= "2025-11-02 00:00:00"
                      (at:to-datetime (at:nth-weekday -5 :sunday ts :timezone "America/New_York")
                                      :timezone "America/New_York")))))
