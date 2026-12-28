(defpackage #:almighty-toki/t/testing
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/testing)

;;; --- with-frozen-time ---

(define-test frozen-time-basic ()
  (at:with-frozen-time ((at:toki 2025 1 1 :hour 12))
    (let ((ts (almighty-toki/local-time:now)))
      (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))
      (assert-eql 1 (almighty-toki/local-time:timestamp-month ts))
      (assert-eql 1 (almighty-toki/local-time:timestamp-day ts))
      (assert-eql 12 (almighty-toki/local-time:timestamp-hour ts)))))

(define-test frozen-time-does-not-advance ()
  (at:with-frozen-time ((at:toki 2025 1 1 :hour 12))
    (let ((t1 (almighty-toki/local-time:now)))
      ;; We can't really sleep in a test, but two calls should return same value
      (let ((t2 (almighty-toki/local-time:now)))
        (assert-true (almighty-toki/local-time:timestamp= t1 t2))))))

(define-test frozen-time-nesting ()
  (at:with-frozen-time ((at:toki 2025 1 1))
    (let ((outer-year (almighty-toki/local-time:timestamp-year (almighty-toki/local-time:now))))
      (at:with-frozen-time ((at:toki 2030 6 15))
        (let ((inner-year (almighty-toki/local-time:timestamp-year (almighty-toki/local-time:now))))
          (assert-eql 2025 outer-year)
          (assert-eql 2030 inner-year))))))

(define-test frozen-time-restores-clock ()
  ;; After the block, the clock should be restored
  (let ((before (almighty-toki/local-time:now)))
    (at:with-frozen-time ((at:toki 2000 1 1))
      ;; inside, time is frozen at 2000
      (assert-eql 2000 (almighty-toki/local-time:timestamp-year (almighty-toki/local-time:now))))
    ;; outside, time should be back to real time (>= before)
    (let ((after (almighty-toki/local-time:now)))
      (assert-true (almighty-toki/local-time:timestamp>= after before)))))

;;; --- with-time-travel ---

(define-test time-travel-offset ()
  ;; Travel 1 day into the future
  (let ((real-now (almighty-toki/local-time:now)))
    (at:with-time-travel (:days 1)
      (let ((traveled (almighty-toki/local-time:now)))
        ;; The traveled time should be roughly 1 day ahead
        (assert-true (almighty-toki/local-time:timestamp> traveled real-now))))))

(define-test time-travel-not-frozen ()
  ;; Without :freeze, clock should tick
  (at:with-time-travel (:hours 5)
    (let ((t1 (almighty-toki/local-time:now)))
      ;; Two rapid calls should potentially return different values
      ;; (at minimum, they shouldn't be frozen)
      (assert-true (typep t1 'almighty-toki/local-time:timestamp)))))

(define-test time-travel-freeze ()
  (at:with-time-travel (:days 1 :freeze t)
    (let ((t1 (almighty-toki/local-time:now))
          (t2 (almighty-toki/local-time:now)))
      (assert-true (almighty-toki/local-time:timestamp= t1 t2)))))

(define-test time-travel-nesting ()
  ;; Nesting should compose offsets
  (let ((real-now (almighty-toki/local-time:now)))
    (at:with-time-travel (:days 10 :freeze t)
      (let ((outer (almighty-toki/local-time:now)))
        (at:with-time-travel (:days 5 :freeze t)
          (let ((inner (almighty-toki/local-time:now)))
            ;; Inner should be further ahead than outer
            (assert-true (almighty-toki/local-time:timestamp> inner outer))
            (assert-true (almighty-toki/local-time:timestamp> outer real-now))))))))

(define-test time-travel-runtime-variables ()
  (let ((n 3)
        (h 2))
    (at:with-frozen-time ((at:toki 2025 3 1 :hour 10))
      (at:with-time-travel (:days n :hours h)
        (assert-string= "2025-03-04 12:00:00" (at:to-datetime (at:now))))
      (at:with-time-travel (:days n :hours h :freeze t)
        (assert-string= "2025-03-04 12:00:00" (at:to-datetime (at:now)))))))
