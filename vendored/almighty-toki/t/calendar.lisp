(defpackage #:almighty-toki/t/calendar
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/calendar)

;;; --- monthrange ---

(define-test monthrange-known-month ()
  ;; March 2025 starts on Saturday (day 5 when Mon=0), has 31 days
  (multiple-value-bind (first-dow ndays)
      (at:monthrange 2025 3)
    (assert-eql 5 first-dow)
    (assert-eql 31 ndays)))

(define-test monthrange-feb-non-leap ()
  (multiple-value-bind (first-dow ndays)
      (at:monthrange 2025 2)
    (declare (ignore first-dow))
    (assert-eql 28 ndays)))

(define-test monthrange-feb-leap ()
  (multiple-value-bind (first-dow ndays)
      (at:monthrange 2024 2)
    (declare (ignore first-dow))
    (assert-eql 29 ndays)))

;;; --- month-calendar ---

(define-test month-calendar-grid-correctness ()
  (let ((cal (at:month-calendar 2025 3)))
    ;; Each row is 7 elements
    (dolist (week cal)
      (assert-eql 7 (length week)))
    ;; Non-zero values should sum to (1+2+...+31) = 496
    (let ((sum (reduce #'+ (mapcar (lambda (week)
                                     (reduce #'+ (remove 0 week)))
                                   cal))))
      (assert-eql 496 sum))))

(define-test month-calendar-rows-of-7 ()
  (let ((cal (at:month-calendar 2025 9)))
    (dolist (week cal)
      (assert-eql 7 (length week)))))

(define-test month-calendar-non-zero-count ()
  ;; March has 31 days
  (let ((cal (at:month-calendar 2025 3)))
    (let ((day-count (reduce #'+ (mapcar (lambda (week)
                                           (count-if #'plusp week))
                                         cal))))
      (assert-eql 31 day-count))))

(define-test month-calendar-custom-firstweekday ()
  (let ((cal (at:month-calendar 2025 3 :firstweekday :sunday)))
    ;; With Sunday start, March 1 (Saturday) should be at position 6 of first row
    (assert-eql 1 (nth 6 (first cal)))))

;;; --- year-calendar ---

(define-test year-calendar-default-4-rows ()
  (let ((ycal (at:year-calendar 2025)))
    (assert-eql 4 (length ycal))
    ;; Each row has 3 months
    (dolist (row ycal)
      (assert-eql 3 (length row)))))

(define-test year-calendar-custom-width ()
  (let ((ycal (at:year-calendar 2025 :width 4)))
    (assert-eql 3 (length ycal))
    (dolist (row ycal)
      (assert-eql 4 (length row)))))

;;; --- format-month ---

(define-test format-month-contains-header ()
  (let ((output (at:format-month 2025 3)))
    (assert-true (search "March" output))
    (assert-true (search "2025" output))))

(define-test format-month-contains-day-header ()
  (let ((output (at:format-month 2025 3)))
    (assert-true (search "Mo" output))
    (assert-true (search "Su" output))))

;;; --- weekday-names ---

(define-test weekday-names-default-short-monday-first ()
  (assert-equal '("Mo" "Tu" "We" "Th" "Fr" "Sa" "Su")
                (at:weekday-names)))

(define-test weekday-names-medium ()
  (assert-equal '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
                (at:weekday-names :style :medium)))

(define-test weekday-names-long ()
  (assert-equal '("Monday" "Tuesday" "Wednesday" "Thursday"
                  "Friday" "Saturday" "Sunday")
                (at:weekday-names :style :long)))

(define-test weekday-names-sunday-first ()
  (assert-equal '("Su" "Mo" "Tu" "We" "Th" "Fr" "Sa")
                (at:weekday-names :firstweekday :sunday))
  (assert-equal '("Sunday" "Monday" "Tuesday" "Wednesday"
                  "Thursday" "Friday" "Saturday")
                (at:weekday-names :firstweekday :sunday :style :long)))

(define-test weekday-names-respects-special-variable ()
  (let ((at:*first-weekday* :friday))
    (assert-equal '("Fr" "Sa" "Su" "Mo" "Tu" "We" "Th")
                  (at:weekday-names))))

;;; --- format-week-header ---

(define-test format-week-header-default ()
  (let ((header (at:format-week-header)))
    (assert-true (search "Mo" header))
    (assert-true (search "Su" header))))

(define-test format-week-header-sunday-start ()
  (let ((header (at:format-week-header :firstweekday :sunday)))
    ;; Su should come first
    (assert-true (< (search "Su" header) (search "Mo" header)))))

;;; --- format-month-html ---

(define-test format-month-html-contains-table ()
  (let ((html (at:format-month-html 2025 3)))
    (assert-true (search "<table" html))
    (assert-true (search "March" html))))

;;; --- iter-month-days ---

(define-test iter-month-days-length-divisible-by-7 ()
  (let ((days (at:iter-month-days 2025 3)))
    (assert-true (zerop (mod (length days) 7)))))

(define-test iter-month-days-correct-day-count ()
  ;; 31 non-zero days in March
  (let ((days (at:iter-month-days 2025 3)))
    (assert-eql 31 (count-if (lambda (pair) (plusp (car pair))) days))))

;;; --- iter-month-dates ---

(define-test iter-month-dates-nil-for-padding ()
  (let ((dates (at:iter-month-dates 2025 3)))
    ;; Should have some NILs for padding
    (assert-true (some #'null dates))
    ;; Non-nil count should be 31
    (assert-eql 31 (count-if #'identity dates))))

;;; --- Timezone independence, formatting & HTML escaping ---

(define-test monthrange-negative-offset-timezone ()
  ;; Negative UTC offset must not shift midnight UTC calendar dates back a day
  (at:with-timezone ("America/New_York")
    (multiple-value-bind (first-dow ndays)
        (at:monthrange 2025 3)
      (assert-eql 5 first-dow)
      (assert-eql 31 ndays))
    (let ((cal (at:month-calendar 2025 3)))
      (assert-eql 1 (nth 5 (first cal))))))

(define-test format-year-alignment-and-spacing ()
  (let* ((output (at:format-year 2025))
         (lines (with-input-from-string (in output)
                  (loop for line = (read-line in nil nil)
                        while line collect line)))
         ;; In 2025, March (column 3) has 6 weeks while Jan and Feb have 5;
         ;; the 6th row containing "31" must sit in column 3, not under January.
         (row6 (find-if (lambda (l) (and (search "31" l)
                                         (not (search "27" l))))
                        lines)))
    (assert-true row6)
    (assert-true (>= (search "31" row6) 44)))
  ;; :spacing controls the gap between side-by-side months
  (let* ((out2 (at:format-year 2025 :spacing 2))
         (out5 (at:format-year 2025 :spacing 5))
         (hdr2 (with-input-from-string (in out2)
                 (loop for line = (read-line in nil nil)
                       when (and line (search "Mo Tu" line)) return line)))
         (hdr5 (with-input-from-string (in out5)
                 (loop for line = (read-line in nil nil)
                       when (and line (search "Mo Tu" line)) return line))))
    ;; Each month is 20 chars wide, so second "Mo" starts at 20+spacing
    (assert-eql 22 (search "Mo" hdr2 :start2 1))
    (assert-eql 25 (search "Mo" hdr5 :start2 1))))

(define-test format-week-header-wider-columns ()
  (let ((header (at:format-week-header :column-width 4)))
    (assert-true (search " Mon" header))
    (assert-true (search " Sun" header))))

(define-test format-month-html-invalid-firstweekday ()
  (assert-error 'error (at:format-month-html 2025 3 :firstweekday :bogus)))

(define-test format-html-escapes-attributes ()
  (let ((html (at:format-year-html 2025 :css "a&b\"<c>.css")))
    (assert-true (search "href=\"a&amp;b&quot;&lt;c&gt;.css\"" html)))
  (let ((html (at:format-month-html 2025 3
                                    :css-classes '("a\"b" "b" "c" "d" "e" "f" "g"))))
    (assert-true (search "class=\"a&quot;b\"" html))))
