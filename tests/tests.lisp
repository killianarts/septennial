(in-package :cl-astronomy-tests)

;; Timestamps
(test test-timestamp
  (is ( (cl-astronomy:timestamp "2024-12-24"))))

;; Timezones
(test test-tz
  (is (local-time::timezone-p (cl-astronomy:tz "Asia/Tokyo")))
  (is (equalp "Asia/Tokyo" (cl-astronomy:tz "Asia/Tokyo"))))

(fiveam:run! 'test-timestamp)
