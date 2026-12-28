(defpackage #:almighty-toki/t/iteration
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/iteration)

;;; --- span ---

(define-test span-year ()
  (multiple-value-bind (start end)
      (at:span (at:toki 2025 3 13) :year)
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year start))
    (assert-eql 1 (almighty-toki/local-time:timestamp-month start))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day start))
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year end))
    (assert-eql 12 (almighty-toki/local-time:timestamp-month end))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day end))))

(define-test span-month ()
  (multiple-value-bind (start end)
      (at:span (at:toki 2025 3 13) :month)
    (assert-eql 3 (almighty-toki/local-time:timestamp-month start))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day start))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month end))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day end))))

(define-test span-week ()
  ;; March 13 2025 is Thursday, week should be Mon Mar 10 - Sun Mar 16
  (multiple-value-bind (start end)
      (at:span (at:toki 2025 3 13) :week)
    (assert-eql 10 (almighty-toki/local-time:timestamp-day start))
    (assert-eql 16 (almighty-toki/local-time:timestamp-day end))))

(define-test span-day ()
  (multiple-value-bind (start end)
      (at:span (at:toki 2025 3 13 :hour 14 :minute 30) :day)
    (assert-eql 13 (almighty-toki/local-time:timestamp-day start))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour start))
    (assert-eql 13 (almighty-toki/local-time:timestamp-day end))
    (assert-eql 23 (almighty-toki/local-time:timestamp-hour end))))

;;; --- Convenience wrappers ---

(define-test year-span-matches-span ()
  (multiple-value-bind (s1 e1) (at:span (at:toki 2025 3 13) :year)
    (multiple-value-bind (s2 e2) (at:year-span (at:toki 2025 3 13))
      (assert-true (almighty-toki/local-time:timestamp= s1 s2))
      (assert-true (almighty-toki/local-time:timestamp= e1 e2)))))

(define-test month-span-matches-span ()
  (multiple-value-bind (s1 e1) (at:span (at:toki 2025 3 13) :month)
    (multiple-value-bind (s2 e2) (at:month-span (at:toki 2025 3 13))
      (assert-true (almighty-toki/local-time:timestamp= s1 s2))
      (assert-true (almighty-toki/local-time:timestamp= e1 e2)))))

;;; --- time-loop (exclusive by default) ---

(define-test time-loop-daily-count ()
  ;; 5 days from Mar 10 to Mar 15 exclusive (10,11,12,13,14)
  (let ((count (at:time-loop for ts
                 from (at:toki 2025 3 10) to (at:toki 2025 3 15) by :days
                 count t)))
    (assert-eql 5 count)))

(define-test time-loop-collect ()
  (let ((days (at:time-loop for ts
                from (at:toki 2025 3 10) to (at:toki 2025 3 13) by :days
                collect (almighty-toki/local-time:timestamp-day ts))))
    (assert-equal '(10 11 12) days)))

(define-test time-loop-step-by-2 ()
  (let ((days (at:time-loop for ts
                from (at:toki 2025 3 10) to (at:toki 2025 3 16) by :days 2
                collect (almighty-toki/local-time:timestamp-day ts))))
    (assert-equal '(10 12 14) days)))

(define-test time-loop-by-hours ()
  (let ((hours (at:time-loop for ts
                 from (at:toki 2025 3 13 :hour 9)
                 to (at:toki 2025 3 13 :hour 12)
                 by :hours
                 collect (almighty-toki/local-time:timestamp-hour ts))))
    (assert-equal '(9 10 11) hours)))

(define-test time-loop-by-months ()
  (let ((months (at:time-loop for ts
                  from (at:toki 2025 1 1) to (at:toki 2025 4 1) by :months
                  collect (almighty-toki/local-time:timestamp-month ts))))
    (assert-equal '(1 2 3) months)))

(define-test time-loop-in-span ()
  ;; month-span end is 23:59:59, so exclusive still captures all 31 days
  (let ((count (at:time-loop for ts in (at:month-span (at:toki 2025 3)) by :days
                 count t)))
    (assert-eql 31 count)))

(define-test time-loop-early-exit ()
  ;; Return the first day >= 15
  (let ((day (at:time-loop for ts
               from (at:toki 2025 3 10) to (at:toki 2025 3 20) by :days
               when (>= (almighty-toki/local-time:timestamp-day ts) 15)
               return (almighty-toki/local-time:timestamp-day ts))))
    (assert-eql 15 day)))

(define-test time-loop-filtering ()
  ;; Count only even days from 10 to 16 exclusive (10,11,12,13,14,15 -> even: 10,12,14)
  (let ((count (at:time-loop for ts
                 from (at:toki 2025 3 10) to (at:toki 2025 3 16) by :days
                 when (evenp (almighty-toki/local-time:timestamp-day ts))
                 count t)))
    (assert-eql 3 count)))

;;; --- :inclusive modifier ---

(define-test time-loop-inclusive ()
  ;; 6 days from Mar 10 to Mar 15 inclusive
  (let ((count (at:time-loop for ts
                 from (at:toki 2025 3 10) to (at:toki 2025 3 15) :inclusive by :days
                 count t)))
    (assert-eql 6 count)))

(define-test time-loop-inclusive-hours ()
  (let ((hours (at:time-loop for ts
                 from (at:toki 2025 3 13 :hour 9)
                 to (at:toki 2025 3 13 :hour 12) :inclusive
                 by :hours
                 collect (almighty-toki/local-time:timestamp-hour ts))))
    (assert-equal '(9 10 11 12) hours)))

;;; --- unbounded iteration ---

(define-test time-loop-unbounded-repeat ()
  ;; Take first 5 biweekly dates
  (let ((days (at:time-loop for ts
                from (at:toki 2025 3 1) by :days 14
                repeat 5
                collect (almighty-toki/local-time:timestamp-day ts))))
    (assert-equal '(1 15 29 12 26) (mapcar (lambda (d) d) days))
    (assert-eql 5 (length days))))

(define-test time-loop-unbounded-until ()
  ;; Step by month until we hit July
  (let ((months (at:time-loop for ts
                  from (at:toki 2025 3 1) by :months
                  until (= (almighty-toki/local-time:timestamp-month ts) 7)
                  collect (almighty-toki/local-time:timestamp-month ts))))
    (assert-equal '(3 4 5 6) months)))

(define-test time-loop-unbounded-return ()
  ;; Find first Monday after a given date
  (let ((day (at:time-loop for ts
               from (at:toki 2025 3 13) by :days
               when (almighty-toki/local-time:monday? ts)
               return (almighty-toki/local-time:timestamp-day ts))))
    (assert-eql 17 day)))

(define-test time-loop-requires-for ()
  ;; The word after TIME-LOOP must be FOR; anything else is a clear error
  ;; rather than a confusing LOOP failure.
  (assert-error 'error
                (macroexpand-1 '(at:time-loop foo ts from (at:toki 2025 3 1)
                                 to (at:toki 2025 3 5) by :days collect ts))))

(define-test time-loop-unbounded-with-for-to-in-body ()
  ;; TO inside body LOOP clauses must not be mistaken for the TIME-LOOP bound
  (let ((res (at:time-loop for d from (at:toki 2025 3 1) by :days
               for i from 1 to 3
               collect (list i (at:day d)))))
    (assert-equal '((1 1) (2 2) (3 3)) res)))

(define-test time-loop-missing-by-signals-error ()
  (assert-error 'error
                (macroexpand-1 '(at:time-loop for d from (at:toki 2025 3 1) collect d))))

(define-test time-loop-negative-and-zero-step ()
  (let ((days (at:time-loop for d from (at:toki 2025 3 5) to (at:toki 2025 3 2) by :days -1
                collect (at:day d))))
    (assert-equal '(5 4 3) days))
  (let ((days (at:time-loop for d from (at:toki 2025 3 5) to (at:toki 2025 3 2) :inclusive by :days -1
                collect (at:day d))))
    (assert-equal '(5 4 3 2) days))
  (assert-error 'error
                (macroexpand-1 '(at:time-loop for d from (at:toki 2025 3 1)
                                 to (at:toki 2025 3 5) by :days 0 collect d))))

(define-test span-respects-explicit-timezone ()
  (at:with-timezone ("UTC")
    ;; 2026-04-01 01:00 JST = 2026-03-31 16:00 UTC
    (let ((ts (at:toki 2026 4 1 :hour 1 :timezone "Asia/Tokyo")))
      (multiple-value-bind (start end) (at:month-span ts :timezone "Asia/Tokyo")
        (assert-string= "2026-04-01 00:00:00" (at:to-datetime start :timezone "Asia/Tokyo"))
        (assert-string= "2026-04-30 23:59:59" (at:to-datetime end :timezone "Asia/Tokyo"))))))
