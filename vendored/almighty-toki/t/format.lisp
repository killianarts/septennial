(defpackage #:almighty-toki/t/format
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/format)

;;; --- to-date ---

(define-test to-date-basic ()
  (assert-string= "2025-03-13"
                   (at:to-date (at:toki 2025 3 13 :hour 14 :minute 30))))

(define-test to-date-zero-padded ()
  (assert-string= "2025-01-05"
                   (at:to-date (at:toki 2025 1 5))))

;;; --- to-time ---

(define-test to-time-basic ()
  (assert-string= "14:30:45"
                   (at:to-time (at:toki 2025 3 13 :hour 14 :minute 30 :second 45))))

(define-test to-time-midnight ()
  (assert-string= "00:00:00"
                   (at:to-time (at:toki 2025 3 13))))

(define-test to-time-zero-padded ()
  (assert-string= "09:05:03"
                   (at:to-time (at:toki 2025 3 13 :hour 9 :minute 5 :second 3))))

;;; --- to-datetime ---

(define-test to-datetime-basic ()
  (assert-string= "2025-03-13 14:30:45"
                   (at:to-datetime (at:toki 2025 3 13 :hour 14 :minute 30 :second 45))))

(define-test to-datetime-midnight ()
  (assert-string= "2025-01-01 00:00:00"
                   (at:to-datetime (at:toki 2025 1 1))))

;;; --- to-human ---

(define-test to-human-basic ()
  (assert-string= "Thu, Mar 13, 2025 2:30 PM"
                   (at:to-human (at:toki 2025 3 13 :hour 14 :minute 30))))

(define-test to-human-midnight ()
  (assert-string= "Thu, Mar 13, 2025 12:00 AM"
                   (at:to-human (at:toki 2025 3 13 :hour 0))))

(define-test to-human-noon ()
  (assert-string= "Thu, Mar 13, 2025 12:00 PM"
                   (at:to-human (at:toki 2025 3 13 :hour 12))))

;;; --- to-iso ---

(define-test to-iso-basic ()
  ;; ISO 8601 local datetime, no offset
  (assert-string= "2025-03-13T14:30:45"
                   (at:to-iso (at:toki 2025 3 13 :hour 14 :minute 30 :second 45))))

(define-test to-iso-midnight ()
  (assert-string= "2025-01-01T00:00:00"
                   (at:to-iso (at:toki 2025 1 1))))

;;; --- to-rfc3339 ---

(define-test to-rfc3339-basic ()
  (at:with-timezone ("UTC")
    (let ((result (at:to-rfc3339 (at:toki 2025 3 13 :hour 14 :minute 30))))
      (assert-true (search "2025-03-13T14:30:00" result))
      (assert-true (or (search "Z" result) (search "+00:00" result))))))

;;; --- to-rfc1123 ---

(define-test to-rfc1123-basic ()
  (let ((result (at:to-rfc1123 (at:toki 2025 3 13 :hour 14 :minute 30 :second 45))))
    ;; RFC 1123: "Thu, 13 Mar 2025 14:30:45 +0000"
    (assert-true (search "Thu" result))
    (assert-true (search "13 Mar 2025" result))
    (assert-true (search "14:30:45" result))))
