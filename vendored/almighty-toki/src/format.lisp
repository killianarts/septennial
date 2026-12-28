(defpackage #:almighty-toki/format
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:resolve-tz-or-default)
  (:import-from #:almighty-toki/local-time
                #:format-timestring
                #:with-decoded-timestamp
                #:+iso-8601-date-format+
                #:+rfc3339-format+
                #:+rfc-1123-format+
                #:+short-day-names+
                #:+short-month-names+)
  (:export #:to-date
           #:to-time
           #:to-datetime
           #:to-human
           #:to-iso
           #:to-rfc3339
           #:to-rfc1123))

(in-package #:almighty-toki/format)

(defvar +time-format+ '((:hour 2) #\: (:min 2) #\: (:sec 2)))

(defvar +datetime-format+
  (append +iso-8601-date-format+ (list #\Space) +time-format+))

(defvar +iso-local-format+
  (append +iso-8601-date-format+ (list #\T) +time-format+))

(macrolet ((define-formatter (name format-spec doc)
             `(defun ,name (ts &key timezone)
                ,doc
                (format-timestring nil ts
                                   :format ,format-spec
                                   :timezone (resolve-tz-or-default timezone)))))
  (define-formatter to-date +iso-8601-date-format+
    "Return TS as an ISO date string: \"YYYY-MM-DD\".")
  (define-formatter to-time +time-format+
    "Return TS as a 24-hour time string: \"HH:MM:SS\".")
  (define-formatter to-datetime +datetime-format+
    "Return TS as \"YYYY-MM-DD HH:MM:SS\".")
  (define-formatter to-iso +iso-local-format+
    "Return TS as ISO 8601 local datetime: \"YYYY-MM-DDTHH:MM:SS\".
Suitable for HTML datetime-local inputs.")
  (define-formatter to-rfc3339 +rfc3339-format+
    "Return TS in RFC 3339 format with fractional seconds and timezone offset.")
  (define-formatter to-rfc1123 +rfc-1123-format+
    "Return TS in RFC 1123 format (HTTP date)."))

(defun to-human (ts &key timezone)
  "Return TS as human-readable string: \"Thu, Mar 13, 2025 2:30 PM\"."
  (with-decoded-timestamp (:hour h :minute m :day d :month mo :year y
                           :day-of-week dow :timezone (resolve-tz-or-default timezone))
      ts
    (format nil "~A, ~A ~D, ~D ~D:~2,'0D ~A"
            (aref +short-day-names+ dow)
            (aref +short-month-names+ mo)
            d y (1+ (mod (1- h) 12)) m (if (>= h 12) "PM" "AM"))))
