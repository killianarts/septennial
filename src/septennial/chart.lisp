;;;; chart.lisp --- Lay the Bet Din Bet El reading chart onto any cycle.
;;;;
;;;; The dated table in readings-data.lisp is the author's chart for one
;;;; septennial cycle, 5783-5789.  This file lays the 175 sedarim onto the
;;;; Shabbatot of any other cycle by the rules the author gave.  The
;;;; visualization module prints the result in the chart's own layout.
;;;;
;;;; A cycle is the seven years after a shemittah year.  It holds two rounds
;;;; of the 175 sedarim:
;;;;
;;;;   round 1  reading 1 on the first Shabbat of Tishri of year 1
;;;;   round 2  reading 1 on the first Shabbat of Nisan of year 4
;;;;
;;;; Each round ends with reading 175 on the last ordinary Shabbat before
;;;; the next round starts.  A festival reading replaces the seder on the
;;;; Shabbatot FESTIVAL-SHABBAT names, and the seder is read the week after.
;;;; There are fewer Shabbatot than sedarim, so some Shabbatot read two.
;;;;
;;;; The author places those pairs by hand: after a festival, to catch up,
;;;; and otherwise where the chart has them, keeping each seder in the same
;;;; month of its round from cycle to cycle.  SCHEDULE-ROUND turns that into
;;;; a least-cost search.  Each seder costs its distance, in months, from
;;;; where the chart puts it; a pair the chart also pairs, or one just after
;;;; a festival, earns a bonus.  On the chart's own cycle the chart itself
;;;; costs nothing, so the search gives it back exactly.


(uiop:define-package #:septennial/chart
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:kday-on-or-before)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute
                #:hebrew-leap-year)
  (:import-from #:septennial/readings
                #:shemittah-reading
                #:torah-reading-seder)
  (:import-from #:septennial/festivals
                #:festival-shabbat
                #:occasions-on)
  (:export #:*reference-cycle*
           #:cycle-start-year
           #:round-start
           #:round-end
           #:round-position
           #:shemittah-chart
           #:chart
           #:chart-p
           #:chart-start-year
           #:chart-opening
           #:chart-rounds
           #:chart-next-start
           #:chart-round
           #:chart-round-p
           #:chart-round-number
           #:chart-round-slots
           #:chart-slot
           #:chart-slot-p
           #:chart-slot-absolute
           #:chart-slot-hebrew-date
           #:chart-slot-sedarim
           #:chart-slot-festival
           #:chart-slot-occasions
           #:chart-seder-date))

(in-package #:septennial/chart)

(defparameter *reference-cycle* 5783
  "First year of the cycle the author's chart dates, and so the cycle every
other one is modelled on.")

;;; Cycles and rounds.

(defun cycle-start-year (year)
  "First year of the septennial cycle containing Hebrew YEAR.
Shemittah years are multiples of seven, so cycles start the year after."
  (- year (mod (1- year) 7)))

(defun first-free-shabbat (absolute)
  "The first Shabbat on or after ABSOLUTE that reads a seder."
  (loop for day = (kday-on-or-before (+ absolute 6) 6) then (+ day 7)
        unless (festival-shabbat day) return day))

(defun round-start (year round)
  "Absolute date of reading 1 of ROUND in the cycle starting YEAR."
  (first-free-shabbat
   (ecase round
     (1 (absolute-from-hebrew (list 7 1 year)))
     (2 (absolute-from-hebrew (list 1 1 (+ year 3)))))))

(defun round-end (year round)
  "The Shabbat before the round after ROUND starts."
  (- (ecase round
       (1 (round-start year 2))
       (2 (round-start (+ year 7) 1)))
     7))

(defun free-shabbatot (from to)
  "Vector of the Shabbatot from FROM to TO, inclusive, that read a seder."
  (coerce (loop for day from from to to by 7
                unless (festival-shabbat day) collect day)
          'vector))

;;; Where in its round a date falls, in months.
;;;
;;; Counted leap-agnostically, so a seder keeps its month across cycles
;;; whose leap years differ: Adar I and Adar II together span one Adar.

(defun month-index (month)
  "Tishri = 0 ... Elul = 11, with Adar, Adar I and Adar II all 5."
  (case month
    ((12 13) 5)
    (t (mod (- month 7) 12))))

(defun month-fraction (month day year)
  (cond ((and (= month 12) (hebrew-leap-year year)) (/ (- day 1) 59d0))
        ((= month 13) (/ (+ day 29) 59d0))
        (t (/ (- day 1) 30d0))))

(defun months (absolute)
  (let* ((hebrew (hebrew-from-absolute absolute))
         (month (extract-month hebrew))
         (year (extract-year hebrew)))
    (+ (* 12 year) (month-index month) (month-fraction month (extract-day hebrew) year))))

(defun round-origin (year round)
  "Months at the start of ROUND's first month: Tishri, or Nisan three
years on."
  (ecase round
    (1 (* 12 year))
    (2 (+ (* 12 (+ year 3)) 6))))

(defun round-position (absolute year round)
  (- (months absolute) (round-origin year round)))

;;; The chart's own placements.

(defvar *reference* (make-hash-table)
  "ROUND -> vector of the absolute date each seder is read on in the
reference cycle, indexed by seder number.")

(defun reference-dates (round)
  (or (gethash round *reference*)
      (setf (gethash round *reference*)
            (let ((dates (make-array 176 :initial-element nil))
                  (year *reference-cycle*))
              (loop for day from (round-start year round) to (round-end year round) by 7
                    do (dolist (reading (shemittah-reading day))
                         (let ((n (torah-reading-seder reading)))
                           (when (and n (null (aref dates n)))
                             (setf (aref dates n) day)))))
              (loop for n from 1 to 175
                    unless (aref dates n)
                      do (error "The reference chart has no date for seder ~d in round ~d."
                                n round))
              dates))))

(defun reference-targets (round)
  "Vector of each seder's position in ROUND of the reference cycle."
  (map 'vector
       (lambda (day) (and day (round-position day *reference-cycle* round)))
       (reference-dates round)))

(defun chart-pairs (round)
  "Seder numbers N that the reference chart reads together with N+1 in
ROUND, other than just after a festival -- those are the chart's own
choices, which later cycles follow."
  (let ((dates (reference-dates round)))
    (loop for n from 1 below 175
          when (and (= (aref dates n) (aref dates (1+ n)))
                    (null (festival-shabbat (- (aref dates n) 7))))
            collect n)))

;;; Placing the sedarim.

(defparameter *chart-pair-bonus* 1d0
  "Months of drift worth trading to pair two sedarim where the chart does.")

(defparameter *festival-pair-bonus* 0.5d0
  "Months of drift worth trading to pair two sedarim just after a festival.")

(defun schedule-round (shabbatot position target pair-bonus)
  "Lay sedarim 1..175 onto the vector SHABBATOT, one or two to a Shabbat.

Seder 1 is read alone on the first, and 175 alone on the last.  POSITION
maps a date to months into the round, TARGET maps a seder to where it
belongs, and PAIR-BONUS maps a seder N and a Shabbat to the reward for
reading N and N+1 together there.  Returns a vector parallel to SHABBATOT
of lists of seder numbers."
  (let* ((m (length shabbatot))
         (slots (- m 2))
         (count 173)
         (inf most-positive-double-float)
         (cost (make-array (list (1+ slots) (1+ count)) :initial-element inf))
         (step (make-array (list (1+ slots) (1+ count)) :initial-element 0)))
    (unless (<= (ceiling count 2) slots count)
      (error "~d Shabbatot cannot hold 175 sedarim one or two at a time." m))
    (setf (aref cost 0 0) 0d0)
    (flet ((drift (n pos) (abs (- pos (funcall target n)))))
      (dotimes (j slots)
        (let* ((day (aref shabbatot (1+ j)))
               (pos (funcall position day)))
          (dotimes (i (1+ count))
            (let ((here (aref cost j i)))
              (when (< here inf)
                (let ((n (+ i 2)))
                  (when (< i count)
                    (let ((next (+ here (drift n pos))))
                      (when (< next (aref cost (1+ j) (1+ i)))
                        (setf (aref cost (1+ j) (1+ i)) next
                              (aref step (1+ j) (1+ i)) 1))))
                  (when (< (1+ i) count)
                    (let ((next (- (+ here (drift n pos) (drift (1+ n) pos))
                                   (funcall pair-bonus n day))))
                      (when (< next (aref cost (1+ j) (+ i 2)))
                        (setf (aref cost (1+ j) (+ i 2)) next
                              (aref step (1+ j) (+ i 2)) 2)))))))))))
    (let ((out (make-array m)))
      (setf (aref out 0) (list 1)
            (aref out (1- m)) (list 175))
      (loop with i = count
            for j from slots downto 1
            for taken = (aref step j i)
            do (setf (aref out j)
                     (loop for k from 1 to taken collect (+ i 2 (- taken) (1- k))))
               (decf i taken))
      out)))

(defun place-round (year round)
  "Alist of (ABSOLUTE . SEDARIM) for ROUND of the cycle starting YEAR."
  (let* ((shabbatot (free-shabbatot (round-start year round) (round-end year round)))
         (targets (reference-targets round))
         (pairs (chart-pairs round))
         (placed (schedule-round
                  shabbatot
                  (lambda (day) (round-position day year round))
                  (lambda (n) (aref targets n))
                  (lambda (n day)
                    (+ (if (member n pairs) *chart-pair-bonus* 0d0)
                       (if (festival-shabbat (- day 7)) *festival-pair-bonus* 0d0))))))
    (map 'list #'cons shabbatot placed)))

;;; The chart.

(defstruct (chart-slot (:constructor %make-chart-slot))
  "One Shabbat of a chart: SEDARIM read on it, or FESTIVAL names when a
festival reading replaces them, and OCCASIONS the chart notes beside the
date."
  absolute
  hebrew-date
  sedarim
  festival
  occasions)

(defstruct (chart-round (:constructor %make-chart-round))
  "One round of 175 sedarim.  SLOTS runs from seder 1 to the Shabbat
before the next round, so it ends with any festivals after seder 175."
  number
  slots)

(defstruct (chart (:constructor %make-chart))
  "A septennial cycle's chart.  OPENING is seder 175 of the previous round
and the festivals between it and this cycle's first seder; NEXT-START is
seder 1 of the next cycle."
  start-year
  opening
  rounds
  next-start)

(defmethod print-object ((chart chart) stream)
  (print-unreadable-object (chart stream :type t)
    (format stream "~d-~d" (chart-start-year chart) (+ 6 (chart-start-year chart)))))

(defun make-slot (absolute &optional sedarim)
  (%make-chart-slot :absolute absolute
                    :hebrew-date (hebrew-from-absolute absolute)
                    :sedarim sedarim
                    :festival (festival-shabbat absolute)
                    :occasions (occasions-on absolute)))

(defun slots-between (from to placed)
  "Slots for every Shabbat from FROM to TO inclusive, taking sedarim from
the alist PLACED."
  (loop for day from from to to by 7
        collect (make-slot day (cdr (assoc day placed)))))

(defun shemittah-chart (year)
  "The chart for the septennial cycle containing Hebrew YEAR."
  (let* ((start (cycle-start-year year))
         (rounds (loop for round from 1 to 2
                       collect (%make-chart-round
                                :number round
                                :slots (slots-between (round-start start round)
                                                      (round-end start round)
                                                      (place-round start round)))))
         (first-day (round-start start 1))
         (previous-175 (loop for day downfrom (- first-day 7) by 7
                             unless (festival-shabbat day) return day)))
    (%make-chart
     :start-year start
     :opening (cons (make-slot previous-175 (list 175))
                    (slots-between (+ previous-175 7) (- first-day 7) '()))
     :rounds rounds
     :next-start (make-slot (round-start (+ start 7) 1) (list 1)))))

(defun chart-seder-date (chart round n)
  "Absolute date seder N is read on in ROUND of CHART."
  (let ((slot (find-if (lambda (slot) (member n (chart-slot-sedarim slot)))
                       (chart-round-slots (nth (1- round) (chart-rounds chart))))))
    (and slot (chart-slot-absolute slot))))
