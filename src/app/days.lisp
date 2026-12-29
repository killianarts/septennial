;;;; days.lisp --- The days that have readings, and what is read on them.
;;;;
;;;; A reading day is a Shabbat or a weekday festival with a Torah reading
;;;; of its own.  They come from the same TIMELINE-ENTRIES and
;;;; WEEKDAY-ENTRIES the HTML pages are built from, so the app and the pages
;;;; always agree: the author's chart for the author's cycle, SHEMITTAH-CHART
;;;; for any other.  Building a cycle lays out its chart, which takes a
;;;; moment, so each cycle is built once and kept.

(uiop:define-package #:septennial-app/days
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-year)
  (:import-from #:calendar/hebrew
                #:hebrew-from-absolute)
  (:import-from #:septennial/chart
                #:cycle-start-year)
  (:import-from #:septennial/visualization/entries
                #:*cycle-rounds-cache*
                #:*overview-cycles*
                #:timeline-entries
                #:timeline-entry-absolute
                #:weekday-entries)
  (:import-from #:septennial-app/dates
                #:date-error
                #:hebrew-day-label)
  (:export #:first-year
           #:last-year
           #:reading-day-on
           #:reading-day-on-or-after
           #:reading-day-before
           #:reading-day-after))

(in-package #:septennial-app/days)

(defun first-year () (first *overview-cycles*))
(defun last-year () (+ 6 (car (last *overview-cycles*))))

(defvar *rounds* (make-hash-table)
  "The charts' rounds, kept for *CYCLE-ROUNDS-CACHE*.")

(defvar *cycles* (make-hash-table)
  "First year of a cycle -> vector of its reading days' entries, in order.")

(defun cycle-of (absolute)
  "First year of the cycle ABSOLUTE is in, after checking it is one the
pages cover."
  (let ((year (extract-year (hebrew-from-absolute absolute))))
    (unless (<= (first-year) year (last-year))
      (error 'date-error
             :message (format nil "~a is outside the cycles covered, ~d to ~d."
                              (hebrew-day-label absolute) (first-year) (last-year))))
    (cycle-start-year year)))

(defun cycle-days (start)
  "Every reading day of the cycle starting in START, as a vector of entries."
  (or (gethash start *cycles*)
      (setf (gethash start *cycles*)
            (let ((*cycle-rounds-cache* *rounds*))
              (coerce (sort (append (timeline-entries start) (weekday-entries start))
                            #'< :key #'timeline-entry-absolute)
                      'vector)))))

(defun reading-day-on-or-after (absolute)
  "The entry of the first reading day on or after ABSOLUTE.  There is always
one within a week, since every Shabbat is one."
  (let* ((start (cycle-of absolute))
         (days (cycle-days start)))
    (or (find-if (lambda (entry) (>= (timeline-entry-absolute entry) absolute)) days)
        (aref (cycle-days (cycle-of (+ absolute 7))) 0))))

(defun reading-day-on (absolute)
  "The entry of ABSOLUTE when something is read on it, else NIL -- NIL too
outside the cycles covered."
  (handler-case
      (find absolute (cycle-days (cycle-of absolute)) :key #'timeline-entry-absolute)
    (date-error () nil)))

(defun reading-day-after (entry)
  "The reading day after ENTRY's."
  (reading-day-on-or-after (1+ (timeline-entry-absolute entry))))

(defun reading-day-before (entry)
  "The reading day before ENTRY's."
  (let* ((absolute (timeline-entry-absolute entry))
         (days (cycle-days (cycle-of (1- absolute)))))
    (or (find-if (lambda (e) (< (timeline-entry-absolute e) absolute)) days :from-end t)
        (let ((earlier (cycle-days (cycle-of (- absolute 7)))))
          (aref earlier (1- (length earlier)))))))
