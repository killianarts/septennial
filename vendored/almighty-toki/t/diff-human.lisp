(defpackage #:almighty-toki/t/diff-human
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/diff-human)

;;; --- Past (relative to now) ---

(define-test diff-just-now ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "just now"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 14 :minute 29 :second 45)))))

(define-test diff-minutes-ago ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "5 minutes ago"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 14 :minute 25)))))

(define-test diff-hours-ago ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "3 hours ago"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 11 :minute 30)))))

(define-test diff-days-ago ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 day ago"
                     (at:diff-for-humans (at:toki 2025 3 12 :hour 14 :minute 30)))))

(define-test diff-weeks-ago ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 week ago"
                     (at:diff-for-humans (at:toki 2025 3 6 :hour 14 :minute 30)))))

(define-test diff-months-ago ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 month ago"
                     (at:diff-for-humans (at:toki 2025 2 13)))))

(define-test diff-years-ago ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 year ago"
                     (at:diff-for-humans (at:toki 2024 3 13)))))

;;; --- Future (relative to now) ---

(define-test diff-in-minutes ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "in 5 minutes"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 14 :minute 35)))))

(define-test diff-in-days ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "in 1 day"
                     (at:diff-for-humans (at:toki 2025 3 14 :hour 14 :minute 30)))))

(define-test diff-in-years ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "in 1 year"
                     (at:diff-for-humans (at:toki 2026 3 13)))))

;;; --- Singular vs plural ---

(define-test diff-singular-day ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 day ago"
                     (at:diff-for-humans (at:toki 2025 3 12 :hour 14 :minute 30)))))

(define-test diff-plural-days ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "2 days ago"
                     (at:diff-for-humans (at:toki 2025 3 11 :hour 14 :minute 30)))))

;;; --- :other keyword ---

(define-test diff-other-before ()
  (assert-string= "3 days before"
                   (at:diff-for-humans (at:toki 2025 3 10)
                                       :other (at:toki 2025 3 13))))

(define-test diff-other-after ()
  (assert-string= "2 days after"
                   (at:diff-for-humans (at:toki 2025 3 15)
                                       :other (at:toki 2025 3 13))))

;;; --- :absolute t ---

(define-test diff-absolute ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "3 days"
                     (at:diff-for-humans (at:toki 2025 3 10) :absolute t))))

;;; --- Calendar month boundaries ---

(define-test diff-month-day-boundaries ()
  ;; 30 days within the same calendar month is 4 weeks, not "0 months"
  (assert-string= "4 weeks before"
                   (at:diff-for-humans (at:toki 2025 3 1)
                                       :other (at:toki 2025 3 31)))
  ;; Jan 31 to Mar 1 (29 days) is 1 month, not "2 months"
  (assert-string= "1 month before"
                   (at:diff-for-humans (at:toki 2025 1 31)
                                       :other (at:toki 2025 3 1)))
  ;; Dec 31 2024 to Dec 1 2025 (335 days) is 11 months, not "1 year"
  (assert-string= "11 months before"
                   (at:diff-for-humans (at:toki 2024 12 31)
                                       :other (at:toki 2025 12 1))))
