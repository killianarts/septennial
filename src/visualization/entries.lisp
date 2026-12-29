;;;; entries.lisp --- One entry per Shabbat, or weekday festival, of a cycle.
;;;;
;;;; Every page is built from these.  The author's cycle is read from the
;;;; author's chart as imported, not from SHEMITTAH-CHART's rebuilding of
;;;; it, so where the two differ (Shabbat Shekalim 5788) the pages show what
;;;; the author wrote; any other cycle is built by SHEMITTAH-CHART.  Festival
;;;; portions come from the author's festival lectionary, since the chart's
;;;; own festival rows run several festivals' readings together.

(uiop:define-package #:septennial/visualization/entries
  (:use #:cl)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute)
  (:import-from #:septennial/readings
                #:shemittah-reading
                #:torah-reading-seder)
  (:import-from #:septennial/festivals
                #:festival-shabbat
                #:festival-shabbat-readings
                #:occasions-on
                #:weekday-festival
                #:weekday-festival-reading)
  (:import-from #:septennial/chart
                #:*reference-cycle*
                #:chart-round-slots
                #:chart-rounds
                #:chart-slot-absolute
                #:chart-slot-festival
                #:chart-slot-sedarim
                #:cycle-start-year
                #:round-end
                #:round-position
                #:round-start
                #:shemittah-chart)
  (:export #:*cycle-rounds-cache*
           #:*overview-cycles*
           #:cycle-rounds
           #:entry-kind
           #:round-month
           #:timeline-entries
           #:timeline-entry
           #:timeline-entry-absolute
           #:timeline-entry-cycle
           #:timeline-entry-festivals
           #:timeline-entry-gregorian-date
           #:timeline-entry-hebrew-date
           #:timeline-entry-occasions
           #:timeline-entry-p
           #:timeline-entry-round
           #:timeline-entry-sedarim
           #:weekday-entries
           #:weekday-p))

(in-package #:septennial/visualization/entries)

(defstruct (timeline-entry (:constructor %make-timeline-entry))
  "One Shabbat.  SEDARIM are the seder numbers read, or FESTIVALS the
(NAME . TORAH-READING) pairs replacing them.  ROUND is 1 or 2 of the cycle
starting in CYCLE."
  cycle
  absolute
  hebrew-date
  gregorian-date
  round
  sedarim
  festivals
  occasions)

(defun chart-sedarim (day)
  "Seder numbers the author's chart reads on DAY."
  (remove-duplicates (remove nil (mapcar #'torah-reading-seder (shemittah-reading day)))
                     :from-end t))

(defvar *cycle-rounds-cache* nil
  "When bound to a hash table, CYCLE-ROUNDS remembers each cycle there, so
writing many pages builds each cycle once.")

(defun cycle-sedarim (year)
  "A function from a Shabbat to the sedarim read on it in the cycle
starting YEAR: the author's chart for the author's cycle, otherwise the
cycle SHEMITTAH-CHART builds."
  (if (= year *reference-cycle*)
      #'chart-sedarim
      (let ((table (make-hash-table)))
        (dolist (round (cycle-rounds year))
          (loop for (day sedarim) in round
                do (setf (gethash day table) sedarim)))
        (lambda (day) (gethash day table)))))

(defun timeline-entries (&optional (year *reference-cycle*))
  "One TIMELINE-ENTRY for every Shabbat of the septennial cycle containing
Hebrew YEAR, from Tishri of its first year to Elul of its seventh.  The
author's cycle is read from the chart; any other is built by
SHEMITTAH-CHART."
  (let* ((year (cycle-start-year year))
         (sedarim-on (cycle-sedarim year))
         (second-round (round-start year 2))
         (first-day (absolute-from-hebrew (list 7 1 year)))
         (last-day (1- (absolute-from-hebrew (list 7 1 (+ year 7))))))
    (loop for day from (+ first-day (mod (- 6 first-day) 7)) to last-day by 7
          collect (let ((sedarim (funcall sedarim-on day)))
                    (%make-timeline-entry
                     :cycle year
                     :absolute day
                     :hebrew-date (hebrew-from-absolute day)
                     :gregorian-date (gregorian-from-absolute day)
                     :round (if (< day second-round) 1 2)
                     :sedarim sedarim
                     :festivals (unless sedarim (festival-shabbat-readings day))
                     :occasions (occasions-on day))))))

(defun weekday-entries (&optional (year *reference-cycle*))
  "One TIMELINE-ENTRY for every weekday of the septennial cycle containing
Hebrew YEAR on which a festival is read, as WEEKDAY-FESTIVAL names them.
Each carries that festival alone, as (NAME . TORAH-READING), in FESTIVALS."
  (let* ((year (cycle-start-year year))
         (second-round (round-start year 2)))
    (loop for day from (absolute-from-hebrew (list 7 1 year))
            below (absolute-from-hebrew (list 7 1 (+ year 7)))
          for name = (weekday-festival day)
          when name
            collect (%make-timeline-entry
                     :cycle year
                     :absolute day
                     :hebrew-date (hebrew-from-absolute day)
                     :gregorian-date (gregorian-from-absolute day)
                     :round (if (< day second-round) 1 2)
                     :festivals (list (cons name (weekday-festival-reading name)))))))

(defun weekday-p (entry)
  (/= 6 (mod (timeline-entry-absolute entry) 7)))

(defun entry-kind (entry)
  (cond ((weekday-p entry) :weekday)
        ((timeline-entry-festivals entry) :festival)
        ((cdr (timeline-entry-sedarim entry)) :pair)
        (t :seder)))

(defun round-month (entry)
  "Months since the start of the entry's round, counting Adar I and II as
one Adar, so the two rounds line up month for month."
  (floor (round-position (timeline-entry-absolute entry)
                         (timeline-entry-cycle entry)
                         (timeline-entry-round entry))))

;;; Each cycle's rounds, as the overviews draw them.

(defparameter *overview-cycles*
  (loop for year from 5741 to 5860 by 7 collect year)
  "First years of the cycles the overview carries: 5741 (1980) to 5860
(2100).  The author's cycle comes from the chart; the rest from
SHEMITTAH-CHART.")

(defun cycle-rounds (year)
  "The two rounds of the cycle containing YEAR, each a list of
(ABSOLUTE SEDARIM FESTIVALS) for every Shabbat from its seder 1 to the
Shabbat before the next round.  The author's cycle reads the chart as
written; any other is built by SHEMITTAH-CHART."
  (let ((start (cycle-start-year year)))
    (when *cycle-rounds-cache*
      (multiple-value-bind (rounds found) (gethash start *cycle-rounds-cache*)
        (when found (return-from cycle-rounds rounds))))
    (let ((rounds (cycle-rounds-1 start)))
      (when *cycle-rounds-cache*
        (setf (gethash start *cycle-rounds-cache*) rounds))
      rounds)))

(defun cycle-rounds-1 (start)
  (progn
    (if (= start *reference-cycle*)
        (loop for round from 1 to 2
              collect (loop for day from (round-start start round)
                              to (round-end start round) by 7
                            collect (let ((sedarim (chart-sedarim day)))
                                      (list day sedarim
                                            (unless sedarim (festival-shabbat day))))))
        (loop for round in (chart-rounds (shemittah-chart start))
              collect (loop for slot in (chart-round-slots round)
                            collect (list (chart-slot-absolute slot)
                                          (chart-slot-sedarim slot)
                                          (chart-slot-festival slot)))))))
