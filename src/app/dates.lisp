;;;; dates.lisp --- Dates as people type them, and as the app prints them.
;;;;
;;;; The library takes dates as (month day year) lists, Nisan being Hebrew
;;;; month 1 and Tishri 7.  Nobody types that.  These read "15 Tishri 5787",
;;;; "Tishrei 15, 5787", "2026-11-07", "11/7/2026" or "7 Nov 2026", check
;;;; that the day exists, and signal DATE-ERROR, which says what is wrong,
;;;; when it does not.

(uiop:define-package #:septennial-app/dates
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian
                #:gregorian-from-absolute
                #:last-day-of-gregorian-month)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute
                #:hebrew-leap-year
                #:hebrew-month-name
                #:last-day-of-hebrew-month)
  (:import-from #:septennial/visualization/labels
                #:gregorian-label
                #:hebrew-label)
  (:export #:date-error
           #:date-error-message
           #:parse-hebrew-date
           #:parse-gregorian-date
           #:today
           #:weekday
           #:day-label
           #:hebrew-day-label
           #:gregorian-day-label))

(in-package #:septennial-app/dates)

(define-condition date-error (error)
  ((message :initarg :message :reader date-error-message))
  (:report (lambda (condition stream)
             (write-string (date-error-message condition) stream))))

(defun fail (control &rest arguments)
  (error 'date-error :message (apply #'format nil control arguments)))

;;; Words and numbers.

(defun tokens (string)
  "STRING split into its words and numbers, lower-cased.  Apostrophes and
hyphens inside a word are dropped, so \"Sh'vat\" is \"shvat\"."
  (let ((tokens '()) (current '()) (kind nil))
    (flet ((finish ()
             (when current
               (let ((text (coerce (nreverse current) 'string)))
                 (push (if (eq kind :number) (parse-integer text) text) tokens))
               (setf current '() kind nil))))
      (loop :for c :across (string-downcase string)
            :do (cond ((digit-char-p c)
                       (unless (eq kind :number) (finish))
                       (setf kind :number)
                       (push c current))
                      ((alpha-char-p c)
                       (unless (eq kind :word) (finish))
                       (setf kind :word)
                       (push c current))
                      ((and (find c "'’`-") (eq kind :word)))
                      (t (finish))))
      (finish))
    (nreverse tokens)))

;;; Weekdays.

(defparameter *weekdays*
  #("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday")
  "Indexed by absolute date minus one, modulo 7: absolute date 1 is a Monday.")

(defun weekday (absolute)
  (aref *weekdays* (mod (1- absolute) 7)))

(defun today ()
  "Today's absolute date, by this machine's clock and time zone."
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (declare (ignore second minute hour))
    (absolute-from-gregorian (list month day year))))

(defun hebrew-day-label (absolute)
  "\"27 Heshvan 5787\"."
  (hebrew-label (hebrew-from-absolute absolute)))

(defun gregorian-day-label (absolute)
  "\"7 Nov 2026\"."
  (gregorian-label (gregorian-from-absolute absolute)))

(defun day-label (absolute)
  "\"Saturday 7 Nov 2026 · 27 Heshvan 5787\"."
  (format nil "~a ~a · ~a" (weekday absolute)
          (gregorian-day-label absolute) (hebrew-day-label absolute)))

;;; Hebrew dates.

(defparameter *hebrew-month-spellings*
  '((1 "nisan" "nissan")
    (2 "iyyar" "iyar" "iyar" "iyyor")
    (3 "sivan" "siwan")
    (4 "tammuz" "tamuz")
    (5 "av" "ab" "menachemav")
    (6 "elul")
    (7 "tishri" "tishrei" "tishre" "tisri")
    (8 "heshvan" "cheshvan" "hesvan" "marcheshvan" "marheshvan" "mar" "chesvan")
    (9 "kislev" "kislew" "chislev" "kislef")
    (10 "teveth" "tevet" "tebeth" "tebet")
    (11 "shevat" "shvat" "shebat" "sebat"))
  "Each Hebrew month but Adar, as the library numbers them, with the ways it
is spelled once lower-cased and stripped of apostrophes.")

(defparameter *adar-first* '("i" "a" "aleph" "alef" "rishon" 1))
(defparameter *adar-second* '("ii" "b" "bet" "beth" "beit" "sheni" 2))

(defun hebrew-month (words year)
  "The library's month number for the month WORDS name in YEAR.  Plain Adar
in a leap year is Adar II, as for Purim; Adar I must be asked for."
  (let ((first (first words)) (rest (rest words)))
    (cond ((string= first "adar")
           (let ((qualifier (first rest)))
             (cond ((member qualifier *adar-second* :test #'equal)
                    (unless (hebrew-leap-year year)
                      (fail "~d is not a leap year, so it has no Adar II." year))
                    13)
                   ((member qualifier *adar-first* :test #'equal) 12)
                   ((null qualifier) (if (hebrew-leap-year year) 13 12))
                   (t (fail "Unknown Adar: ~a." qualifier)))))
          (t
           (when (and (string= first "mar") rest)
             (setf first (format nil "mar~a" (first rest)) rest (rest rest)))
           (when rest
             (fail "Unexpected words after the month: ~{~a~^ ~}." rest))
           (or (car (find-if (lambda (entry) (member first (rest entry) :test #'string=))
                             *hebrew-month-spellings*))
               (fail "Unknown Hebrew month: ~a." first))))))

(defun parse-hebrew-date (string)
  "The absolute date of the Hebrew date STRING, as \"15 Tishri 5787\",
\"Tishrei 15, 5787\" or \"14 Adar II 5787\".  Signals DATE-ERROR."
  (let* ((tokens (tokens string))
         (words '()) (numbers '()))
    (when (null tokens) (fail "Type a Hebrew date, such as 15 Tishri 5787."))
    ;; \"Adar 1\" and \"Adar 2\" name a month, when there are two numbers besides.
    (loop :for token :in tokens
          :for previous = nil :then this
          :for this = token
          :do (if (and (integerp token) (member token '(1 2))
                       (equal previous "adar")
                       (= 3 (count-if #'integerp tokens)))
                  (push token words)
                  (if (integerp token) (push token numbers) (push token words))))
    (setf words (nreverse words) numbers (nreverse numbers))
    (unless words (fail "Name the month, such as 15 Tishri 5787."))
    (unless (= 2 (length numbers))
      (fail "Give a day and a year with the month, such as 15 Tishri 5787."))
    (let* ((year (find-if (lambda (n) (> n 31)) numbers))
           (day (find-if (lambda (n) (<= n 31)) numbers)))
      (unless (and year day (/= year day))
        (fail "Give the year in full, such as 5787."))
      (let ((month (hebrew-month words year)))
        (unless (<= 1 day (last-day-of-hebrew-month month year))
          (fail "~a ~d has ~d days."
                (hebrew-month-name month year)
                year (last-day-of-hebrew-month month year)))
        (absolute-from-hebrew (list month day year))))))

;;; Gregorian dates.

(defparameter *gregorian-months*
  '("january" "february" "march" "april" "may" "june" "july" "august"
    "september" "october" "november" "december"))

(defun gregorian-month (word)
  "1 to 12 for a month name or its first three letters or more."
  (or (and (>= (length word) 3)
           (let ((n (position-if (lambda (name) (eql 0 (search word name)))
                                 *gregorian-months*)))
             (and n (1+ n))))
      (and (string= word "sept") 9)
      (fail "Unknown month: ~a." word)))

(defun parse-gregorian-date (string)
  "The absolute date of the Gregorian date STRING, as \"2026-11-07\",
\"11/7/2026\" (month first), \"7 Nov 2026\" or \"November 7, 2026\".
Signals DATE-ERROR."
  (let* ((tokens (remove-if (lambda (token) (member token '("st" "nd" "rd" "th") :test #'equal))
                            (tokens string)))
         (words (remove-if #'integerp tokens))
         (numbers (remove-if-not #'integerp tokens))
         month day year)
    (when (null tokens) (fail "Type a date, such as 2026-11-07."))
    (cond ((and (null words) (= 3 (length numbers)))
           (if (> (first numbers) 31)
               (destructuring-bind (y m d) numbers (setf year y month m day d))
               (destructuring-bind (m d y) numbers (setf year y month m day d))))
          ((and (= 1 (length words)) (= 2 (length numbers)))
           (setf month (gregorian-month (first words))
                 year (find-if (lambda (n) (> n 31)) numbers)
                 day (find-if (lambda (n) (<= n 31)) numbers))
           (unless (and year day)
             (fail "Give the year in full, such as 2026.")))
          (t (fail "Type a date such as 2026-11-07, 11/7/2026 or 7 Nov 2026.")))
    (unless (<= 1 month 12) (fail "There is no month ~d." month))
    (when (< year 100) (fail "Give the year in full, such as 2026."))
    (unless (<= 1 day (last-day-of-gregorian-month month year))
      (fail "~a ~d has ~d days." (string-capitalize (nth (1- month) *gregorian-months*))
            year (last-day-of-gregorian-month month year)))
    (absolute-from-gregorian (list month day year))))
