(defpackage #:almighty-toki/t/creation
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/creation)

;;; --- toki constructor ---

(define-test toki-year-only ()
  (let ((ts (at:toki 2025)))
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))
    (assert-eql 1 (almighty-toki/local-time:timestamp-month ts))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day ts))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour ts))
    (assert-eql 0 (almighty-toki/local-time:timestamp-minute ts))
    (assert-eql 0 (almighty-toki/local-time:timestamp-second ts))))

(define-test toki-year-month ()
  (let ((ts (at:toki 2025 3)))
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month ts))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day ts))))

(define-test toki-year-month-day ()
  (let ((ts (at:toki 2025 3 13)))
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))
    (assert-eql 3 (almighty-toki/local-time:timestamp-month ts))
    (assert-eql 13 (almighty-toki/local-time:timestamp-day ts))))

(define-test toki-with-time-components ()
  (let ((ts (at:toki 2025 3 13 :hour 14 :minute 30 :second 45)))
    (assert-eql 14 (almighty-toki/local-time:timestamp-hour ts))
    (assert-eql 30 (almighty-toki/local-time:timestamp-minute ts))
    (assert-eql 45 (almighty-toki/local-time:timestamp-second ts))))

(define-test toki-with-nsec ()
  (let ((ts (at:toki 2025 3 13 :hour 14 :minute 30 :second 45 :nsec 123456789)))
    (assert-eql 123456789 (almighty-toki/local-time:nsec-of ts))))

(define-test toki-with-timezone-string ()
  (let ((ts (at:toki 2025 3 13 :hour 14 :minute 30 :timezone "Asia/Tokyo")))
    (assert-true (typep ts 'almighty-toki/local-time:timestamp))
    ;; The timestamp represents a specific instant; verify it was created
    ;; in Tokyo timezone by checking the decoded hour in that timezone
    (let ((tz (almighty-toki/local-time:find-timezone-by-location-name "Asia/Tokyo")))
      (assert-eql 14 (almighty-toki/local-time:timestamp-hour ts :timezone tz)))))

(define-test toki-with-timezone-object ()
  (let ((ts (at:toki 2025 3 13 :hour 12 :timezone almighty-toki/local-time:+utc-zone+)))
    (assert-eql 12 (almighty-toki/local-time:timestamp-hour ts :timezone almighty-toki/local-time:+utc-zone+))))

;;; --- Type guarantee ---

(define-test toki-returns-toki-type ()
  (let ((ts (at:toki 2026 3)))
    (assert-eql 'at:toki (type-of ts))
    (assert-true (typep ts 'almighty-toki/local-time:timestamp))))

;;; --- local-time interop ---

(define-test toki-local-time-interop ()
  (let ((ts (at:toki 2025 3)))
    (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))))

;;; --- Defaults ---

(define-test toki-defaults ()
  (let ((ts (at:toki 2025)))
    (assert-eql 1 (almighty-toki/local-time:timestamp-month ts))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day ts))
    (assert-eql 0 (almighty-toki/local-time:timestamp-hour ts))
    (assert-eql 0 (almighty-toki/local-time:timestamp-minute ts))
    (assert-eql 0 (almighty-toki/local-time:timestamp-second ts))))

;;; --- Edge cases ---

(define-test toki-leap-year-valid ()
  (let ((ts (at:toki 2024 2 29)))
    (assert-eql 29 (almighty-toki/local-time:timestamp-day ts))
    (assert-eql 2 (almighty-toki/local-time:timestamp-month ts))))

(define-test toki-leap-year-invalid ()
  (assert-error 'error (at:toki 2025 2 29)))

(define-test toki-invalid-timezone ()
  (assert-error 'error (at:toki 2025 3 13 :timezone "Fake/Zone")))

(define-test toki-unknown-keyword-signals-error ()
  (assert-error 'error (at:toki 2025 3 13 :bogus 1)))

;;; --- tomorrow ---

(define-test tomorrow-basic ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    (let ((ts (at:tomorrow)))
      (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))
      (assert-eql 3 (almighty-toki/local-time:timestamp-month ts))
      (assert-eql 14 (almighty-toki/local-time:timestamp-day ts))
      (assert-eql 0 (almighty-toki/local-time:timestamp-hour ts)))))

(define-test tomorrow-with-timezone ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    (let* ((ts (at:tomorrow :timezone "Asia/Tokyo"))
           (tz (almighty-toki/local-time:find-timezone-by-location-name "Asia/Tokyo")))
      (assert-eql 14 (almighty-toki/local-time:timestamp-day ts :timezone tz)))))

(define-test tomorrow-year-boundary ()
  (at:with-frozen-time ((at:toki 2025 12 31))
    (let ((ts (at:tomorrow)))
      (assert-eql 2026 (almighty-toki/local-time:timestamp-year ts))
      (assert-eql 1 (almighty-toki/local-time:timestamp-month ts))
      (assert-eql 1 (almighty-toki/local-time:timestamp-day ts)))))

(define-test tomorrow-returns-toki-type ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    (assert-eql 'at:toki (type-of (at:tomorrow)))))

;;; --- yesterday ---

(define-test yesterday-basic ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    (let ((ts (at:yesterday)))
      (assert-eql 2025 (almighty-toki/local-time:timestamp-year ts))
      (assert-eql 3 (almighty-toki/local-time:timestamp-month ts))
      (assert-eql 12 (almighty-toki/local-time:timestamp-day ts)))))

(define-test yesterday-with-timezone ()
  (at:with-frozen-time ((at:toki 2025 3 13 :hour 12 :timezone almighty-toki/local-time:+utc-zone+))
    (let* ((ts (at:yesterday :timezone "America/New_York"))
           (tz (almighty-toki/local-time:find-timezone-by-location-name "America/New_York")))
      (assert-eql 12 (almighty-toki/local-time:timestamp-day ts :timezone tz)))))

(define-test yesterday-year-boundary ()
  (at:with-frozen-time ((at:toki 2025 1 1))
    (let ((ts (at:yesterday)))
      (assert-eql 2024 (almighty-toki/local-time:timestamp-year ts))
      (assert-eql 12 (almighty-toki/local-time:timestamp-month ts))
      (assert-eql 31 (almighty-toki/local-time:timestamp-day ts)))))

(define-test yesterday-returns-toki-type ()
  (at:with-frozen-time ((at:toki 2025 3 13))
    (assert-eql 'at:toki (type-of (at:yesterday)))))

;;; --- from-timestamp ---

(define-test from-timestamp-epoch ()
  (let ((ts (at:from-timestamp 0)))
    (assert-eql 1970 (almighty-toki/local-time:timestamp-year ts :timezone almighty-toki/local-time:+utc-zone+))
    (assert-eql 1 (almighty-toki/local-time:timestamp-month ts :timezone almighty-toki/local-time:+utc-zone+))
    (assert-eql 1 (almighty-toki/local-time:timestamp-day ts :timezone almighty-toki/local-time:+utc-zone+))))

(define-test from-timestamp-known-value ()
  (let ((ts (at:from-timestamp 1710345600)))
    (assert-true (typep ts 'almighty-toki/local-time:timestamp))
    (assert-eql 2024 (almighty-toki/local-time:timestamp-year ts :timezone almighty-toki/local-time:+utc-zone+))))

(define-test from-timestamp-negative ()
  (let ((ts (at:from-timestamp -86400)))
    (assert-eql 1969 (almighty-toki/local-time:timestamp-year ts :timezone almighty-toki/local-time:+utc-zone+))
    (assert-eql 12 (almighty-toki/local-time:timestamp-month ts :timezone almighty-toki/local-time:+utc-zone+))
    (assert-eql 31 (almighty-toki/local-time:timestamp-day ts :timezone almighty-toki/local-time:+utc-zone+))))

(define-test from-timestamp-with-timezone ()
  (let* ((ts (at:from-timestamp 1710345600 :timezone "Europe/Berlin"))
         (tz (almighty-toki/local-time:find-timezone-by-location-name "Europe/Berlin")))
    ;; Same instant, but can be decoded in Berlin timezone
    (assert-true (typep ts 'almighty-toki/local-time:timestamp))
    (assert-eql 2024 (almighty-toki/local-time:timestamp-year ts :timezone tz))))

(define-test from-timestamp-returns-toki-type ()
  (assert-eql 'at:toki (type-of (at:from-timestamp 0))))

;;; --- DST regression tests ---

(define-test tomorrow-and-yesterday-across-dst-explicit-tz ()
  (at:with-timezone ("UTC")
    ;; Spring-forward in America/New_York: 2025-03-09 02:00 jumps to 03:00
    (at:with-frozen-time ((at:toki 2025 3 9 :hour 12 :timezone "America/New_York"))
      (let ((tom (at:tomorrow :timezone "America/New_York")))
        (assert-string= "2025-03-10 00:00:00"
                        (at:to-datetime tom :timezone "America/New_York"))))
    (at:with-frozen-time ((at:toki 2025 3 10 :hour 12 :timezone "America/New_York"))
      (let ((yest (at:yesterday :timezone "America/New_York")))
        (assert-string= "2025-03-09 00:00:00"
                        (at:to-datetime yest :timezone "America/New_York"))))
    ;; Fall-back in America/New_York: 2025-11-02 02:00 repeats 01:00
    (at:with-frozen-time ((at:toki 2025 11 2 :hour 12 :timezone "America/New_York"))
      (let ((tom (at:tomorrow :timezone "America/New_York")))
        (assert-string= "2025-11-03 00:00:00"
                        (at:to-datetime tom :timezone "America/New_York"))))
    (at:with-frozen-time ((at:toki 2025 11 3 :hour 12 :timezone "America/New_York"))
      (let ((yest (at:yesterday :timezone "America/New_York")))
        (assert-string= "2025-11-02 00:00:00"
                        (at:to-datetime yest :timezone "America/New_York"))))))
