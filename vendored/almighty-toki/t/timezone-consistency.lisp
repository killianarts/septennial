(defpackage #:almighty-toki/t/timezone-consistency
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/timezone-consistency)

;;; These tests create timestamps near midnight in a non-UTC timezone
;;; where the UTC date differs from the local date. All functions should
;;; agree on the local date, not the UTC date.
;;;
;;; Key example: 2026-03-15 01:00 Asia/Tokyo = 2026-03-14 16:00 UTC
;;; March 15, 2026 is a Sunday in both calendars, but the UTC date is
;;; March 14 (Saturday).

;;; --- Properties ---

(define-test quarter-respects-timezone ()
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 3 15 :hour 1)))
      ;; March => Q1 in Tokyo; UTC sees March 14 which is still Q1,
      ;; but test a month boundary: April 1 01:00 JST = March 31 UTC
      (assert-eql 1 (at:quarter ts))))
  ;; April 1 01:00 JST = March 31 16:00 UTC
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 4 1 :hour 1)))
      (assert-eql 2 (at:quarter ts)))))

(define-test quarter-explicit-timezone-kwarg ()
  ;; Create in Tokyo, query with explicit timezone
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 4 1 :hour 1)))
      ;; In UTC this is March 31 => Q1
      (assert-eql 1 (at:quarter ts :timezone "UTC"))
      ;; In Tokyo this is April 1 => Q2
      (assert-eql 2 (at:quarter ts :timezone "Asia/Tokyo")))))

(define-test day-of-year-respects-timezone ()
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 3 15 :hour 1)))
      ;; March 15 = day 74
      (assert-eql 74 (at:day-of-year ts)))))

(define-test days-in-month-of-respects-timezone ()
  ;; March 1 01:00 JST = Feb 28 16:00 UTC
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 3 1 :hour 1)))
      ;; In Tokyo it's March (31 days)
      (assert-eql 31 (at:days-in-month-of ts))
      ;; In UTC it's February (28 days in 2026)
      (assert-eql 28 (at:days-in-month-of ts :timezone "UTC")))))

;;; --- Predicates ---

(define-test weekend?-respects-timezone ()
  ;; 2026-03-15 is Sunday. At 01:00 JST, UTC date is March 14 (Saturday).
  ;; Both are weekend days, so test with a weekday boundary instead:
  ;; 2026-03-16 is Monday. At 01:00 JST = March 15 (Sunday) in UTC.
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2026 3 16 :hour 1)))
      ;; In Tokyo: Monday => not weekend
      (assert-false (at:weekend? ts))
      ;; In UTC: Sunday => weekend
      (assert-true (at:weekend? ts :timezone "UTC")))))

(define-test same-month?-respects-timezone ()
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts1 (at:toki 2026 4 1 :hour 1))   ; April 1 JST = March 31 UTC
          (ts2 (at:toki 2026 4 15 :hour 12))) ; April 15 in both
      ;; In Tokyo both are April
      (assert-true (at:same-month? ts1 ts2))
      ;; In UTC ts1 is March, ts2 is April
      (assert-false (at:same-month? ts1 ts2 :timezone "UTC")))))

(define-test same-year?-respects-timezone ()
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts1 (at:toki 2027 1 1 :hour 1))   ; Jan 1 JST = Dec 31 2026 UTC
          (ts2 (at:toki 2027 6 15)))
      ;; In Tokyo both are 2027
      (assert-true (at:same-year? ts1 ts2))
      ;; In UTC ts1 is 2026, ts2 is 2027
      (assert-false (at:same-year? ts1 ts2 :timezone "UTC")))))

(define-test leap-year?-respects-timezone ()
  ;; 2028 is a leap year, 2027 is not
  ;; Jan 1 2028 01:00 JST = Dec 31 2027 UTC
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts (at:toki 2028 1 1 :hour 1)))
      (assert-true (at:leap-year? ts))
      (assert-false (at:leap-year? ts :timezone "UTC")))))

(define-test yesterday?-tomorrow?-respect-timezone ()
  ;; 2026-03-15 01:00 JST = 2026-03-14 16:00 UTC
  (at:with-timezone ("Asia/Tokyo")
    (at:with-frozen-time ((at:toki 2026 3 15 :hour 1 :timezone "Asia/Tokyo"))
      (assert-true (at:today? (at:toki 2026 3 15 :hour 12 :timezone "Asia/Tokyo")))
      (assert-true (at:yesterday? (at:toki 2026 3 14 :hour 12 :timezone "Asia/Tokyo")))
      (assert-true (at:tomorrow? (at:toki 2026 3 16 :hour 12 :timezone "Asia/Tokyo"))))))

;;; --- Boundaries ---

(define-test start-of-day-respects-timezone ()
  (at:with-timezone ("Asia/Tokyo")
    (let* ((ts (at:toki 2026 3 15 :hour 1))
           (start (at:start-of ts :day)))
      ;; Start of March 15 in Tokyo should be midnight March 15 JST
      (assert-eql 15 (almighty-toki/local-time:timestamp-day start
                        :timezone (almighty-toki/local-time:find-timezone-by-location-name "Asia/Tokyo")))
      (assert-eql 0 (almighty-toki/local-time:timestamp-hour start
                       :timezone (almighty-toki/local-time:find-timezone-by-location-name "Asia/Tokyo"))))))

(define-test start-of-week-respects-timezone ()
  ;; 2026-03-16 (Monday) at 01:00 JST = 2026-03-15 (Sunday) in UTC
  (at:with-timezone ("Asia/Tokyo")
    (let* ((ts (at:toki 2026 3 16 :hour 1))
           (start (at:start-of ts :week)))
      ;; In Tokyo, March 16 is Monday, so start of week is March 16 itself
      (assert-eql 16 (almighty-toki/local-time:timestamp-day start
                        :timezone (almighty-toki/local-time:find-timezone-by-location-name "Asia/Tokyo"))))))

(define-test end-of-month-respects-timezone ()
  ;; April 1 01:00 JST = March 31 UTC
  (at:with-timezone ("Asia/Tokyo")
    (let* ((ts (at:toki 2026 4 1 :hour 1))
           (eom (at:end-of ts :month)))
      ;; End of April in Tokyo should be April 30
      (assert-eql 30 (almighty-toki/local-time:timestamp-day eom
                        :timezone (almighty-toki/local-time:find-timezone-by-location-name "Asia/Tokyo"))))))

;;; --- Diff-for-humans ---

(define-test diff-for-humans-respects-timezone ()
  ;; Two timestamps that are in different months depending on timezone
  (at:with-timezone ("Asia/Tokyo")
    (let ((ts1 (at:toki 2026 4 1 :hour 1))    ; April 1 JST = March 31 UTC
          (ts2 (at:toki 2025 4 1 :hour 1)))    ; April 1 JST = March 31 UTC
      ;; In Tokyo: exactly 12 months apart => "1 year"
      (assert-string-equal "1 year before"
                           (at:diff-for-humans ts2 :other ts1)))))
