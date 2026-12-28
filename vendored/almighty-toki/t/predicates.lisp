(defpackage #:almighty-toki/t/predicates
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/predicates)

;;; --- today? ---

(define-test today?-true-various-times ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-true (at:today? (at:toki 2025 3 13 :hour 0)))
    (assert-true (at:today? (at:toki 2025 3 13 :hour 12)))
    (assert-true (at:today? (at:toki 2025 3 13 :hour 23 :minute 59 :second 59)))))

(define-test today?-false-adjacent ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-false (at:today? (at:toki 2025 3 12)))
    (assert-false (at:today? (at:toki 2025 3 14)))))

(define-test today?-midnight ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 0 :minute 0 :second 0))
    (assert-true (at:today? (at:toki 2025 3 13 :hour 0)))))

;;; --- yesterday? ---

(define-test yesterday?-true ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-true (at:yesterday? (at:toki 2025 3 12)))
    (assert-true (at:yesterday? (at:toki 2025 3 12 :hour 23 :minute 59)))))

(define-test yesterday?-false ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-false (at:yesterday? (at:toki 2025 3 11)))
    (assert-false (at:yesterday? (at:toki 2025 3 13)))))

;;; --- tomorrow? ---

(define-test tomorrow?-true ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-true (at:tomorrow? (at:toki 2025 3 14)))
    (assert-true (at:tomorrow? (at:toki 2025 3 14 :hour 12)))))

(define-test tomorrow?-false ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-false (at:tomorrow? (at:toki 2025 3 15)))
    (assert-false (at:tomorrow? (at:toki 2025 3 13)))))

;;; --- past? / future? ---

(define-test past?-true ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-true (at:past? (at:toki 2025 1 1)))
    (assert-true (at:past? (at:toki 2020 6 15)))))

(define-test past?-false ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-false (at:past? (at:toki 2030 1 1)))))

(define-test future?-true ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-true (at:future? (at:toki 2030 1 1)))))

(define-test future?-false ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14))
    (assert-false (at:future? (at:toki 2020 1 1)))))

;;; --- leap-year? ---

(define-test leap-year?-integer-true ()
  (assert-true (at:leap-year? 2024))
  (assert-true (at:leap-year? 2000)))

(define-test leap-year?-integer-false ()
  (assert-true (not (at:leap-year? 2025)))
  (assert-true (not (at:leap-year? 1900))))

(define-test leap-year?-timestamp ()
  (assert-true (at:leap-year? (at:toki 2024 6 15)))
  (assert-false (at:leap-year? (at:toki 2025 6 15))))

(define-test leap-year?-century-rule ()
  ;; Divisible by 100 but not 400 => not leap
  (assert-false (at:leap-year? 1900))
  (assert-false (at:leap-year? 2100))
  ;; Divisible by 400 => leap
  (assert-true (at:leap-year? 2000))
  (assert-true (at:leap-year? 2400)))

;;; --- weekend? ---

(define-test weekend?-saturday ()
  ;; March 15 2025 is Saturday
  (assert-true (at:weekend? (at:toki 2025 3 15))))

(define-test weekend?-sunday ()
  ;; March 16 2025 is Sunday
  (assert-true (at:weekend? (at:toki 2025 3 16))))

(define-test weekend?-weekday ()
  ;; March 13 2025 is Thursday
  (assert-false (at:weekend? (at:toki 2025 3 13))))

;;; --- same-day? / same-month? / same-year? ---

(define-test same-day?-true ()
  (assert-true (at:same-day? (at:toki 2025 3 13 :hour 14)
                             (at:toki 2025 3 13 :hour 20))))

(define-test same-day?-false ()
  (assert-false (at:same-day? (at:toki 2025 3 13)
                              (at:toki 2025 3 14))))

(define-test same-month?-true ()
  (assert-true (at:same-month? (at:toki 2025 3 1)
                               (at:toki 2025 3 31))))

(define-test same-month?-false ()
  (assert-false (at:same-month? (at:toki 2025 3 15)
                                (at:toki 2025 4 15)))
  ;; Different years, same month number
  (assert-false (at:same-month? (at:toki 2024 3 15)
                                (at:toki 2025 3 15))))

(define-test same-year?-true ()
  (assert-true (at:same-year? (at:toki 2025 1 1)
                              (at:toki 2025 12 31))))

(define-test same-year?-false ()
  (assert-false (at:same-year? (at:toki 2024 12 31)
                               (at:toki 2025 1 1))))

;;; --- before? / after? ---

(define-test before?-basic ()
  (assert-true (at:before? (at:toki 2025 3 13) (at:toki 2025 3 15)))
  (assert-false (at:before? (at:toki 2025 3 15) (at:toki 2025 3 13))))

(define-test before?-equal-returns-nil ()
  (let ((ts (at:toki 2025 3 13)))
    (assert-false (at:before? ts ts))))

(define-test after?-basic ()
  (assert-true (at:after? (at:toki 2025 3 15) (at:toki 2025 3 13)))
  (assert-false (at:after? (at:toki 2025 3 13) (at:toki 2025 3 15))))

(define-test after?-equal-returns-nil ()
  (let ((ts (at:toki 2025 3 13)))
    (assert-false (at:after? ts ts))))

;;; --- between? ---

(define-test between?-inclusive-start ()
  (let ((start (at:toki 2025 3 13 :hour 14))
        (end (at:toki 2025 3 15 :hour 9)))
    (assert-true (at:between? start start end))))

(define-test between?-inclusive-end ()
  (let ((start (at:toki 2025 3 13 :hour 14))
        (end (at:toki 2025 3 15 :hour 9)))
    (assert-true (at:between? end start end))))

(define-test between?-inside ()
  (let ((start (at:toki 2025 3 13 :hour 14))
        (end (at:toki 2025 3 15 :hour 9)))
    (assert-true (at:between? (at:toki 2025 3 14) start end))))

(define-test between?-outside ()
  (let ((start (at:toki 2025 3 13 :hour 14))
        (end (at:toki 2025 3 15 :hour 9)))
    (assert-false (at:between? (at:toki 2025 3 10) start end))
    (assert-false (at:between? (at:toki 2025 3 20) start end))))

;;; --- toki= / same? ---

(define-test same?-equal ()
  (let ((ts (at:toki 2025 3 13 :hour 14)))
    (assert-true (at:same? ts ts))
    (assert-true (at:toki= ts ts))))

(define-test same?-different ()
  (assert-false (at:same? (at:toki 2025 3 13) (at:toki 2025 3 14)))
  (assert-false (at:toki= (at:toki 2025 3 13) (at:toki 2025 3 14))))

;;; --- toki/= / not-same? ---

(define-test not-same?-different ()
  (assert-true (at:not-same? (at:toki 2025 3 13) (at:toki 2025 3 14)))
  (assert-true (at:toki/= (at:toki 2025 3 13) (at:toki 2025 3 14))))

(define-test not-same?-equal ()
  (let ((ts (at:toki 2025 3 13)))
    (assert-false (at:not-same? ts ts))
    (assert-false (at:toki/= ts ts))))

;;; --- toki< / toki> (aliases for before? / after?) ---

(define-test toki<-basic ()
  (assert-true (at:toki< (at:toki 2025 3 13) (at:toki 2025 3 15)))
  (assert-false (at:toki< (at:toki 2025 3 15) (at:toki 2025 3 13))))

(define-test toki>-basic ()
  (assert-true (at:toki> (at:toki 2025 3 15) (at:toki 2025 3 13)))
  (assert-false (at:toki> (at:toki 2025 3 13) (at:toki 2025 3 15))))

;;; --- toki<= / same-or-before? ---

(define-test same-or-before?-before ()
  (assert-true (at:same-or-before? (at:toki 2025 3 13) (at:toki 2025 3 15)))
  (assert-true (at:toki<= (at:toki 2025 3 13) (at:toki 2025 3 15))))

(define-test same-or-before?-equal ()
  (let ((ts (at:toki 2025 3 13)))
    (assert-true (at:same-or-before? ts ts))
    (assert-true (at:toki<= ts ts))))

(define-test same-or-before?-after ()
  (assert-false (at:same-or-before? (at:toki 2025 3 15) (at:toki 2025 3 13)))
  (assert-false (at:toki<= (at:toki 2025 3 15) (at:toki 2025 3 13))))

;;; --- toki>= / same-or-after? ---

(define-test same-or-after?-after ()
  (assert-true (at:same-or-after? (at:toki 2025 3 15) (at:toki 2025 3 13)))
  (assert-true (at:toki>= (at:toki 2025 3 15) (at:toki 2025 3 13))))

(define-test same-or-after?-equal ()
  (let ((ts (at:toki 2025 3 13)))
    (assert-true (at:same-or-after? ts ts))
    (assert-true (at:toki>= ts ts))))

(define-test same-or-after?-before ()
  (assert-false (at:same-or-after? (at:toki 2025 3 13) (at:toki 2025 3 15)))
  (assert-false (at:toki>= (at:toki 2025 3 13) (at:toki 2025 3 15))))

;;; --- Explicit :timezone keyword ---

(define-test relative-day-predicates-explicit-timezone ()
  ;; 2026-03-15 01:00 JST = 2026-03-14 16:00 UTC
  (at:with-frozen-time ((at:toki 2026 3 15 :hour 1 :timezone "Asia/Tokyo"))
    (assert-true (at:today? (at:toki 2026 3 15 :hour 12 :timezone "Asia/Tokyo")
                            :timezone "Asia/Tokyo"))
    (assert-true (at:yesterday? (at:toki 2026 3 14 :hour 12 :timezone "Asia/Tokyo")
                                :timezone "Asia/Tokyo"))
    (assert-true (at:tomorrow? (at:toki 2026 3 16 :hour 12 :timezone "Asia/Tokyo")
                               :timezone "Asia/Tokyo")))
  (assert-true (at:same-day? (at:toki 2026 3 15 :hour 1 :timezone "Asia/Tokyo")
                             (at:toki 2026 3 15 :hour 23 :timezone "Asia/Tokyo")
                             :timezone "Asia/Tokyo"))
  (assert-false (at:same-day? (at:toki 2026 3 15 :hour 1 :timezone "Asia/Tokyo")
                              (at:toki 2026 3 15 :hour 23 :timezone "Asia/Tokyo")
                              :timezone "UTC")))
