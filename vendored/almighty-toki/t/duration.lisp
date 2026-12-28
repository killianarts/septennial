(defpackage #:almighty-toki/t/duration
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/duration)

;;; --- Constructor / accessors ---

(define-test duration-basic ()
  (let ((d (at:duration :days 5)))
    (assert-eql 5 (at:duration-days d))
    (assert-eql 0 (at:duration-hours d))))

(define-test duration-multiple-units ()
  (let ((d (at:duration :years 2 :months 3 :days 15 :hours 4)))
    (assert-eql 2 (at:duration-years d))
    (assert-eql 3 (at:duration-months d))
    (assert-eql 15 (at:duration-days d))
    (assert-eql 4 (at:duration-hours d))))

(define-test duration-defaults-to-zero ()
  (let ((d (at:duration)))
    (assert-eql 0 (at:duration-years d))
    (assert-eql 0 (at:duration-months d))
    (assert-eql 0 (at:duration-weeks d))
    (assert-eql 0 (at:duration-days d))
    (assert-eql 0 (at:duration-hours d))
    (assert-eql 0 (at:duration-minutes d))
    (assert-eql 0 (at:duration-seconds d))
    (assert-eql 0 (at:duration-nanoseconds d))))

(define-test duration-type-check ()
  (let ((d (at:duration :days 1)))
    (assert-true (typep d 'at:duration))))

;;; --- toki- ---

(define-test toki--basic-difference ()
  (let ((d (at:toki- (at:toki 2025 3 1) (at:toki 2025 3 15))))
    (assert-true (typep d 'at:duration))))

(define-test toki--order-matters-absolute ()
  ;; By default absolute=t, so order shouldn't matter for magnitude
  (let ((d1 (at:toki- (at:toki 2025 3 1) (at:toki 2025 3 15)))
        (d2 (at:toki- (at:toki 2025 3 15) (at:toki 2025 3 1))))
    (assert-eql (at:total-seconds d1) (at:total-seconds d2))))

(define-test toki--same-timestamp-zero ()
  (let ((d (at:toki- (at:toki 2025 3 1) (at:toki 2025 3 1))))
    (assert-true (at:duration-zerop d))))

(define-test toki--cross-year ()
  (let ((d (at:toki- (at:toki 2024 6 1) (at:toki 2025 3 13))))
    (assert-true (plusp (at:total-seconds d)))))

;;; --- toki+ ---

(define-test toki+-add-duration ()
  (let* ((ts (at:toki 2025 1 1))
         (d (at:duration :months 2 :days 14))
         (result (at:toki+ ts d)))
    (assert-true (typep result 'almighty-toki/local-time:timestamp))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month result))
    (assert-eql 15 (almighty-toki/local-time:timestamp-day result))))

(define-test toki+-returns-toki-type ()
  (let ((result (at:toki+ (at:toki 2025 3 13) (at:duration :days 1))))
    (assert-eql 'at:toki (type-of result))))

;;; --- in-* conversions ---

(define-test in-hours-exact ()
  ;; 2 days + 12 hours = 60 hours
  (let ((d (at:duration :days 2 :hours 12)))
    (assert-eql 60 (at:in-hours d))))

(define-test in-days-approximate ()
  ;; 1 year ≈ 365.25 days
  (let ((d (at:duration :years 2)))
    (assert-true (plusp (at:in-days d)))))

;;; --- total-seconds ---

(define-test total-seconds-hours-minutes ()
  (let ((d (at:duration :hours 2 :minutes 30)))
    (assert-eql 9000 (at:total-seconds d))))

(define-test total-seconds-days ()
  (let ((d (at:duration :days 1)))
    (assert-eql 86400 (at:total-seconds d))))

(define-test total-seconds-zero ()
  (let ((d (at:duration)))
    (assert-eql 0 (at:total-seconds d))))

;;; --- in-words ---

(define-test in-words-plural ()
  (let ((d (at:duration :days 5 :hours 3)))
    (assert-string= "5 days 3 hours" (at:in-words d))))

(define-test in-words-singular ()
  (let ((d (at:duration :days 1)))
    (assert-string= "1 day" (at:in-words d))))

(define-test in-words-zero-omitted ()
  (let ((d (at:duration :years 0 :months 0 :days 5)))
    (assert-string= "5 days" (at:in-words d))))

(define-test in-words-zero-duration ()
  (let ((d (at:duration)))
    (assert-string= "0 seconds" (at:in-words d))))

(define-test in-words-with-weeks ()
  (let ((d (at:duration :weeks 2 :days 3)))
    (assert-string= "2 weeks 3 days" (at:in-words d))))

;;; --- duration+ / duration- ---

(define-test duration+-component-wise ()
  (let ((result (at:duration+ (at:duration :days 5 :hours 3)
                              (at:duration :days 2 :hours 8))))
    (assert-eql 7 (at:duration-days result))
    (assert-eql 11 (at:duration-hours result))))

(define-test duration--component-wise ()
  (let ((result (at:duration- (at:duration :days 10 :hours 5)
                              (at:duration :days 3 :hours 2))))
    (assert-eql 7 (at:duration-days result))
    (assert-eql 3 (at:duration-hours result))))

;;; --- duration-zerop ---

(define-test duration-zerop-true ()
  (assert-true (at:duration-zerop (at:duration))))

(define-test duration-zerop-false ()
  (assert-false (at:duration-zerop (at:duration :days 1))))

;;; --- duration-negate ---

(define-test duration-negate-basic ()
  (let ((result (at:duration-negate (at:duration :days 5 :hours 3))))
    (assert-eql -5 (at:duration-days result))
    (assert-eql -3 (at:duration-hours result))))

;;; --- Nanoseconds & negative in-words ---

(define-test total-seconds-nanoseconds ()
  (assert-eql 2 (at:total-seconds (at:duration :nanoseconds 2000000000)))
  (assert-eql 1.5d0 (at:total-seconds (at:duration :nanoseconds 1500000000))))

(define-test toki+-and-toki--nanoseconds ()
  (let ((ts (at:toki+ (at:toki 2025 1 1) (at:duration :nanoseconds 500000000))))
    (assert-eql 500000000 (almighty-toki/local-time:nsec-of ts)))
  (let ((d (at:toki- (at:toki 2025 1 1 :nsec 500) (at:toki 2025 1 1 :nsec 0))))
    (assert-eql 500 (at:duration-nanoseconds d)))
  (let ((d (at:toki- (at:toki 2025 1 1 :nsec 0) (at:toki 2025 1 1 :nsec 500) :absolute nil)))
    (assert-eql -500 (at:duration-nanoseconds d))))

(define-test in-words-negative-and-mixed-signs ()
  (assert-string= "-5 days" (at:in-words (at:duration :days -5)))
  (assert-string= "-2 days 3 hours" (at:in-words (at:duration :days -2 :hours -3)))
  (assert-string= "2 days -3 hours" (at:in-words (at:duration :days 2 :hours -3))))
