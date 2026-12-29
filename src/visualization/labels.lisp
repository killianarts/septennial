;;;; labels.lisp --- Dates and names as the pages print them, and JSON.

(uiop:define-package #:septennial/visualization/labels
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-month-name
                #:last-month-of-hebrew-year)
  (:import-from #:septennial/visualization/entries
                #:timeline-entry-absolute
                #:timeline-entry-hebrew-date
                #:weekday-p)
  (:export #:*gregorian-months*
           #:gregorian-label
           #:gregorian-span
           #:hebrew-label
           #:hebrew-months
           #:json-array
           #:json-string
           #:month-label
           #:month-name
           #:month-slot
           #:weekday-name
           #:year-label))

(in-package #:septennial/visualization/labels)

(defparameter *gregorian-months*
  #("" "Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defun gregorian-label (date)
  (format nil "~d ~a ~d" (extract-day date)
          (aref *gregorian-months* (extract-month date)) (extract-year date)))

(defun month-name (hebrew)
  (hebrew-month-name (extract-month hebrew) (extract-year hebrew)))

(defun hebrew-label (hebrew)
  (format nil "~d ~a ~d" (extract-day hebrew) (month-name hebrew) (extract-year hebrew)))

(defun month-label (entries)
  "\"Tishri 5783\", or \"Adar I – Adar II 5784\" when ENTRIES span two months."
  (let ((months (remove-duplicates
                 (mapcar (lambda (entry)
                           (let ((hebrew (timeline-entry-hebrew-date entry)))
                             (cons (month-name hebrew) (extract-year hebrew))))
                         entries)
                 :test #'equal :from-end t)))
    (if (every (lambda (m) (= (cdr m) (cdr (first months)))) months)
        (format nil "~{~a~^ – ~} ~d" (mapcar #'car months) (cdr (first months)))
        (format nil "~{~a~^ – ~}"
                (mapcar (lambda (m) (format nil "~a ~d" (car m) (cdr m))) months)))))

(defparameter *weekday-names*
  #("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday")
  "Indexed by absolute date modulo 7: absolute date 1 is a Monday.")

(defun weekday-name (entry)
  "The day of the week of a weekday ENTRY, or NIL for a Shabbat."
  (when (weekday-p entry)
    (aref *weekday-names* (mod (1- (timeline-entry-absolute entry)) 7))))

(defun year-label (year cycle)
  "\"Year 1 · 2022–23\" for YEAR of the cycle starting CYCLE."
  (let ((start (gregorian-from-absolute (absolute-from-hebrew (list 7 1 year))))
        (index (1+ (- year cycle))))
    (format nil "Year ~d~:[~; (shemittah)~] · ~d–~2,'0d"
            index (= index 7) (extract-year start) (mod (1+ (extract-year start)) 100))))

(defun hebrew-months (year)
  "The months of Hebrew YEAR in order, from Tishri."
  (append (loop for month from 7 to (last-month-of-hebrew-year year) collect month)
          (loop for month from 1 to 6 collect month)))

(defun gregorian-span (from to)
  "\"Sep – Oct 2022\", or \"Dec 2022 – Jan 2023\", for the absolute days FROM
to TO."
  (let ((a (gregorian-from-absolute from))
        (b (gregorian-from-absolute to)))
    (flet ((month (date) (aref *gregorian-months* (extract-month date))))
      (if (= (extract-year a) (extract-year b))
          (format nil "~a – ~a ~d" (month a) (month b) (extract-year b))
          (format nil "~a ~d – ~a ~d" (month a) (extract-year a) (month b) (extract-year b))))))

(defun month-slot (month)
  "Column of Hebrew MONTH in a year's row: Tishri 0 ... Adar I 5, Adar II 6,
Nisan 7 ... Elul 12."
  (if (>= month 7) (- month 7) (+ month 6)))

;;; JSON, for the scripts.  Pages carry their data as JSON inside <script>
;;; elements, which RAW! passes through unescaped.

(defun json-string (string)
  "STRING as a JSON string literal, safe inside a <script> element."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across string
          do (case c
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               ((#\< #\> #\&) (format out "\\u~4,'0x" (char-code c)))
               (t (if (< (char-code c) 32)
                      (format out "\\u~4,'0x" (char-code c))
                      (write-char c out)))))
    (write-char #\" out)))

(defun json-array (strings)
  (format nil "[~{~a~^,~}]" (mapcar #'json-string strings)))
