;;;; calendar.lisp --- The cycle as a calendar.
;;;;
;;;; One grid per Hebrew month, Sunday to Shabbat.  Every day shows its
;;;; Hebrew date with the Gregorian under it; a day with a reading shows it,
;;;; and opens the readings dialog like a timeline card.  Every day can be
;;;; linked to, as #d and its absolute date, which the calendar overview
;;;; does.

(uiop:define-package #:shemittah/visualization/calendar
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute
                #:last-day-of-hebrew-month)
  (:import-from #:shemittah/readings
                #:shemittah-seder)
  (:import-from #:shemittah/chart
                #:round-start)
  (:import-from #:shemittah/visualization/entries
                #:entry-kind
                #:timeline-entry-absolute
                #:timeline-entry-cycle
                #:timeline-entry-festivals
                #:timeline-entry-sedarim)
  (:import-from #:shemittah/visualization/labels
                #:*gregorian-months*
                #:gregorian-span
                #:hebrew-months
                #:month-name
                #:year-label)
  (:import-from #:shemittah/visualization/timeline
                #:entry-data
                #:entry-label
                #:entry-tags
                #:year-bar)
  (:export #:calendar-layout))

(in-package #:shemittah/visualization/calendar)

(defparameter *calendar-weekdays*
  '(("Sun" . "Sun") ("Mon" . "Mon") ("Tue" . "Tue") ("Wed" . "Wed")
    ("Thu" . "Thu") ("Fri" . "Fri") ("Shabbat" . "Shab"))
  "Column headings, each with the shorter one a phone shows.")

(defun day-readings (entry)
  "The readings of ENTRY, as a calendar cell shows them."
  (</> (div :class "reading"
         (if (timeline-entry-festivals entry)
             (loop for (name . reading) in (timeline-entry-festivals entry)
                   collect (</> (div :class "fname" name))
                   when reading
                     collect (</> (div :class "ref" reading)))
             (loop for n in (timeline-entry-sedarim entry)
                   collect (</> (div (span :class "num" (princ-to-string n))
                                     " "
                                     (span :class "ref"
                                       (or (getf (shemittah-seder n) :verses) ""))))))
         (entry-tags entry))))

(defun calendar-day (day entry)
  "The calendar cell for the absolute DAY, whose readings are ENTRY's."
  (let* ((hebrew (hebrew-from-absolute day))
         (gregorian (gregorian-from-absolute day))
         (column (1+ (mod day 7)))
         (attributes
           (list* :class (format nil "day~:[~; sat~]~@[ ~(~a~)~]"
                                 (= column 7) (and entry (entry-kind entry)))
                  :id (format nil "d~d" day)
                  :style (and (= 1 (extract-day hebrew))
                              (format nil "grid-column: ~d" column))
                  (and entry
                       (list* :tabindex "0" :role "button" :aria-haspopup "dialog"
                              :aria-label (entry-label entry)
                              (entry-data entry))))))
    (</> (div attributes
           (div :class "dates"
             (span :class "hd" (princ-to-string (extract-day hebrew)))
             (span :class "gd" (format nil "~d ~a" (extract-day gregorian)
                                       (aref *gregorian-months* (extract-month gregorian)))))
           (when entry (day-readings entry))))))

(defun calendar-month (month year cycle entries-by-day)
  "The grid of Hebrew MONTH of YEAR, in the cycle starting CYCLE."
  (let* ((first (absolute-from-hebrew (list month 1 year)))
         (last (+ first (1- (last-day-of-hebrew-month month year))))
         (round (if (< last (round-start cycle 2)) 1 2)))
    (</> (section :class "cal-month"
           (h3 (format nil "~a ~d" (month-name (list month 1 year)) year)
               (small (gregorian-span first last))
               (small :class "round" (format nil "Round ~d" round)))
           (div :class "cal-grid"
             (loop for (long . short) in *calendar-weekdays*
                   collect (</> (div :class "dow" :data-short short long)))
             (loop for day from first to last
                   collect (calendar-day day (gethash day entries-by-day))))))))

(defun calendar-layout (entries)
  (let ((cycle (timeline-entry-cycle (first entries)))
        (by-day (make-hash-table)))
    (dolist (entry entries)
      (setf (gethash (timeline-entry-absolute entry) by-day) entry))
    (</> (<> (year-bar cycle)
             (main :class "calendar"
               (loop for year from cycle repeat 7
                     collect (</> (h2 :class "cal-year" :id (format nil "y~d" year)
                                    (princ-to-string year)
                                    (small (year-label year cycle))))
                     append (loop for month in (hebrew-months year)
                                  collect (calendar-month month year cycle by-day))))))))
