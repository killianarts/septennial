;;;; timeline.lisp --- The cycle as a timeline of Shabbatot.
;;;;
;;;; The chart in data/bimodal.html is laid out by seder, with the two
;;;; rounds' dates side by side.  This turns it around: one entry per
;;;; Shabbat, in date order, carrying the seder or sedarim read that day, or
;;;; the festival portion that replaces them.  Weekday festivals -- yom tov,
;;;; chol hamoed, Chanukah, Purim and the fasts -- appear between the
;;;; Shabbatot in a colour of their own: they have readings of their own
;;;; but move no seder.
;;;;
;;;; Two layouts:
;;;;
;;;;   :CYCLE   all seven years on one line, by year and month
;;;;   :ROUNDS  the two 3½-year rounds side by side, month against month,
;;;;            so Tishri of round 1 sits beside Nisan of round 2, and a
;;;;            curve joins each seder's two readings

(uiop:define-package #:shemittah/visualization/timeline
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year)
  (:import-from #:shemittah/readings
                #:shemittah-seder)
  (:import-from #:shemittah/chart
                #:*reference-cycle*
                #:round-start)
  (:import-from #:shemittah/visualization/static
                #:*links-script*)
  (:import-from #:shemittah/visualization/entries
                #:entry-kind
                #:round-month
                #:timeline-entry-absolute
                #:timeline-entry-cycle
                #:timeline-entry-festivals
                #:timeline-entry-gregorian-date
                #:timeline-entry-hebrew-date
                #:timeline-entry-occasions
                #:timeline-entry-round
                #:timeline-entry-sedarim
                #:weekday-p)
  (:import-from #:shemittah/visualization/labels
                #:gregorian-label
                #:hebrew-label
                #:month-label
                #:month-name
                #:weekday-name
                #:year-label)
  (:import-from #:shemittah/visualization/page
                #:colour-key
                #:cycle-name
                #:inline-script
                #:views)
  (:export #:cycle-timeline
           #:entry-data
           #:entry-label
           #:entry-tags
           #:page-header
           #:rounds-timeline
           #:year-bar))

(in-package #:shemittah/visualization/timeline)

;;; A card.

(defun entry-data (entry)
  "The data attributes the readings dialog reads from ENTRY's card, as a
plist: its sedarim or festivals, and its date."
  (let ((names (format nil "~{~a~^|~}" (mapcar #'car (timeline-entry-festivals entry)))))
    (list :data-sedarim (and (timeline-entry-sedarim entry)
                             (format nil "~{~d~^ ~}" (timeline-entry-sedarim entry)))
          :data-festivals (and (timeline-entry-festivals entry) (not (weekday-p entry)) names)
          :data-weekday (and (timeline-entry-festivals entry) (weekday-p entry) names)
          :data-date (format nil "~@[~a, ~]~a · ~a"
                             (weekday-name entry)
                             (hebrew-label (timeline-entry-hebrew-date entry))
                             (gregorian-label (timeline-entry-gregorian-date entry))))))

(defun entry-label (entry)
  "\"All readings for sedarim 43 and 44\", as the card's accessible name."
  (format nil "All readings for ~a"
          (if (timeline-entry-festivals entry)
              (format nil "~{~a~^ and ~}" (mapcar #'car (timeline-entry-festivals entry)))
              (format nil "~:[seder~;sedarim~] ~{~d~^ and ~}"
                      (cdr (timeline-entry-sedarim entry)) (timeline-entry-sedarim entry)))))

(defun entry-tags (entry)
  "The names the chart gives ENTRY's Shabbat -- Shabbat Shuvah and the like."
  (when (timeline-entry-occasions entry)
    (</> (div :class "tags"
           (mapcar (lambda (occasion) (</> (span occasion)))
                   (timeline-entry-occasions entry))))))

(defun entry-card (entry)
  "ENTRY as a timeline item: its date, and a card of its readings."
  (let ((hebrew (timeline-entry-hebrew-date entry))
        (weekday (weekday-name entry)))
    (</> (li (list* :class (format nil "entry ~(~a~)" (entry-kind entry))
                    :id (format nil "d~d" (timeline-entry-absolute entry))
                    (entry-data entry))
           (div :class "when"
             (span :class "hd"
               (when weekday (</> (small (subseq weekday 0 3))))
               (format nil "~:[~; ~]~d ~a" weekday (extract-day hebrew) (month-name hebrew)))
             (span :class "gd" (gregorian-label (timeline-entry-gregorian-date entry))))
           (div :class "card" :tabindex "0" :role "button" :aria-haspopup "dialog"
                :aria-label (entry-label entry)
             (if (timeline-entry-festivals entry)
                 (loop for (name . reading) in (timeline-entry-festivals entry)
                       collect (</> (div :class "line"
                                      (span :class "fname" name)
                                      (span :class "ref" (or reading "")))))
                 (loop for n in (timeline-entry-sedarim entry)
                       for seder = (shemittah-seder n)
                       collect (</> (div :class "line"
                                      (span :class "num" (princ-to-string n))
                                      (span :class "ref" (or (getf seder :verses) ""))
                                      (span :class "he" :dir "rtl" :lang "he"
                                        (or (getf seder :title) ""))))))
             (entry-tags entry))))))

;;; The page's header, shared by the timelines and the calendar.

(defun page-header (title entries layout links cycles)
  "The heading, description, key and counts of a page showing ENTRIES, one
cycle's.  With LINKS, links to the other pages and a menu of CYCLES."
  (let ((year (timeline-entry-cycle (first entries))))
    (flet ((count-kind (kind) (count kind entries :key #'entry-kind)))
      (</> (header
             (h1 title)
             (p :class "sub"
               (format nil "The Bet Din Bet El septennial Torah cycle, ~a: every Shabbat and what is read on it, ~:[as the chart builder lays it out from the author's ~a chart by the author's rules~;from the author's chart (bimodal.html)~]. Festival portions are from the author's festival lectionary."
                       (cycle-name year) (= year *reference-cycle*)
                       (cycle-name *reference-cycle*)))
             (colour-key)
             (p :class "stats"
               (span (format nil "~d Shabbatot" (- (length entries) (count-kind :weekday))))
               (span (format nil "~d with one seder" (count-kind :seder)))
               (span (format nil "~d with two" (count-kind :pair)))
               (span (format nil "~d festival" (count-kind :festival)))
               (span (format nil "~d weekday festival days" (count-kind :weekday))))
             (when links (views layout year cycles)))))))

(defun year-bar (cycle)
  "The bar of links to each year of the cycle starting CYCLE."
  (</> (nav :class "bar"
         (div (loop for year from cycle repeat 7
                    collect (</> (a :href (format nil "#y~d" year) (princ-to-string year))))))))

;;; All seven years.

(defun cycle-timeline (entries)
  (let* ((cycle (timeline-entry-cycle (first entries)))
         (starts (list (round-start cycle 1) (round-start cycle 2)))
         (year nil)
         (month nil)
         (items '()))
    (dolist (entry entries)
      (let* ((hebrew (timeline-entry-hebrew-date entry))
             (this-year (extract-year hebrew))
             (this-month (extract-month hebrew))
             (round (position (timeline-entry-absolute entry) starts)))
        (unless (eql this-year year)
          (setf year this-year month nil)
          (push (</> (li :class "year" :id (format nil "y~d" year)
                       (h2 (princ-to-string year) (small (year-label year cycle)))))
                items))
        (unless (eql this-month month)
          (setf month this-month)
          (push (</> (li :class "month" (h3 (format nil "~a ~d" (month-name hebrew) year))))
                items))
        (when round
          (push (</> (li :class "marker"
                       (format nil "Round ~d begins: seder 1 on ~a" (1+ round) (hebrew-label hebrew))))
                items))
        (push (entry-card entry) items)))
    (</> (<> (year-bar cycle)
             (main (ol :class "timeline" (nreverse items)))))))

;;; The two rounds side by side.

(defun round-span (entries round)
  "\"6 Tishri 5783 – 4 Adar 5786\": seder 1 to seder 175 of ROUND."
  (let* ((own (remove round entries :key #'timeline-entry-round :test-not #'eql))
         (first (find 1 own :key #'timeline-entry-sedarim :test #'member))
         (last (find 175 own :key #'timeline-entry-sedarim :test #'member :from-end t)))
    (format nil "~a – ~a"
            (hebrew-label (timeline-entry-hebrew-date first))
            (hebrew-label (timeline-entry-hebrew-date last)))))

(defun rounds-timeline (entries)
  (let ((months (1+ (reduce #'max entries :key #'round-month))))
    (</> (<>
           (main :class "rounds"
             (svg :id "links" :aria-hidden "true")
             (div :class "rounds-head"
               (loop for round from 1 to 2
                     collect (</> (div (format nil "Round ~d" round)
                                       (small (round-span entries round))))))
             (loop for k below months
                   collect
                   (</> (section :class "mrow"
                          (div :class "label" (format nil "Month ~d of the round" (1+ k)))
                          (loop for round from 1 to 2
                                for cell = (remove-if-not
                                            (lambda (entry)
                                              (and (= round (timeline-entry-round entry))
                                                   (= k (round-month entry))))
                                            entries)
                                collect (</> (div :class (format nil "cell r~d" round)
                                               (when cell
                                                 (</> (<> (h3 (span :class "which"
                                                                (format nil "Round ~d · " round))
                                                              (month-label cell))
                                                          (ol :class "timeline"
                                                            (mapcar #'entry-card cell))))))))))))
           (inline-script *links-script*)))))
