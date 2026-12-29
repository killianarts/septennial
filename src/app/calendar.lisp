;;;; calendar.lisp --- A month at a time, by Hebrew or Gregorian months.
;;;;
;;;; Each day shows both dates, what is read on it, and when candles are lit
;;;; that evening or havdalah is made.  A day is pressed as a whole: it shows
;;;; its readings, or those of the next day that has some.  The days are a
;;;; grid whose rows are all one height, and today is ringed.  By Hebrew months the header says whether
;;;; the year is a leap year, and Adar I and Adar II are marked wherever they
;;;; show, so the thirteenth month is hard to miss.

(uiop:define-package #:septennial-app/calendar
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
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
  (:import-from #:septennial/visualization/entries
                #:entry-kind
                #:timeline-entry-festivals
                #:timeline-entry-sedarim)
  (:import-from #:septennial/visualization/labels
                #:hebrew-months)
  (:import-from #:septennial-app/days
                #:reading-day-on)
  (:import-from #:septennial-app/times
                #:day-havdalah
                #:evening-candles)
  (:export #:dark-theme-p
           #:kind-tint
           #:view
           #:view-mode
           #:view-for
           #:calendar-view))

(in-package #:septennial-app/calendar)

(defun dark-theme-p ()
  "True when the current theme has a dark background."
  (multiple-value-bind (r g b)
      (bolt:unpack-color (bolt:theme-setting (bolt:current-theme) :background))
    (< (+ (* 299 r) (* 587 g) (* 114 b)) 128000)))

(defun adar-color ()
  "Amber for Adar and leap-year notes, legible on light and dark themes."
  (if (dark-theme-p) "#e0a040" "#8c5300"))

(defparameter *tints*
  '(:seder (:accent :alpha 0.18)
    :pair (:accent :alpha 0.32)
    :festival ("#a066e0" :alpha 0.25)
    :weekday ("#e0a040" :alpha 0.22)
    :leap ("#e0a040" :alpha 0.19)
    :day (:text :alpha 0.06)
    :around (:text :alpha 0.025))
  "Cell backgrounds, as colours of the theme the window is drawn in: a
Shabbat that reads a seder (two, :PAIR), one whose seder a festival
replaces, a weekday festival, an ordinary day of the month, and a day of
the weeks around it.  Translucent, and the accent the theme's, so they
suit a light window and a dark one.")

(defun kind-tint (kind)
  "The background of a day of KIND, as ENTRY-KIND names them."
  (getf *tints* kind))

(defparameter *gregorian-month-names*
  '("January" "February" "March" "April" "May" "June" "July" "August"
    "September" "October" "November" "December"))

(defparameter *short-months*
  #("" "Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

;;; Which month is shown.

(defstruct (view (:constructor make-view (mode month year)))
  "The month the calendar shows: MODE :HEBREW or :GREGORIAN, and the
MONTH and YEAR in that calendar (Hebrew months numbered as the library
does, Nisan 1 ... Adar II 13)."
  mode month year)

(defun view-for (absolute &optional (mode :hebrew))
  "The view of the month, in MODE's calendar, that holds ABSOLUTE."
  (let ((date (if (eq mode :hebrew) (hebrew-from-absolute absolute) (gregorian-from-absolute absolute))))
    (make-view mode (extract-month date) (extract-year date))))

(defun hebrew-p (view) (eq (view-mode view) :hebrew))

(defun month-span (view)
  "The first and last absolute days of VIEW's month."
  (let ((month (view-month view)) (year (view-year view)))
    (if (hebrew-p view)
        (let ((first (absolute-from-hebrew (list month 1 year))))
          (values first (+ first (last-day-of-hebrew-month month year) -1)))
        (let ((first (absolute-from-gregorian (list month 1 year))))
          (values first (+ first (last-day-of-gregorian-month month year) -1))))))

(defun months-of (view &optional (year (view-year view)))
  "VIEW's calendar's months of YEAR, in order: Tishri to Elul, or January
to December."
  (if (hebrew-p view) (hebrew-months year) (loop :for m :from 1 :to 12 :collect m)))

(defun month-name (view &optional (month (view-month view)) (year (view-year view)))
  (if (hebrew-p view)
      (hebrew-month-name month year)
      (nth (1- month) *gregorian-month-names*)))

(defun step-month (view delta)
  "VIEW moved DELTA months on (or back), into the next year when it runs out."
  (multiple-value-bind (first last) (month-span view)
    (view-for (if (plusp delta) (1+ last) (1- first)) (view-mode view))))

(defun step-year (view delta)
  "VIEW in the same month DELTA years on.  Adar II in a year without one is
Adar."
  (let ((year (+ (view-year view) delta))
        (month (view-month view)))
    (when (and (hebrew-p view) (= month 13) (not (hebrew-leap-year year)))
      (setf month 12))
    (make-view (view-mode view) month year)))

(defun switch-mode (view)
  "The other calendar's month holding the middle of VIEW's."
  (multiple-value-bind (first last) (month-span view)
    (view-for (floor (+ first last) 2) (if (hebrew-p view) :gregorian :hebrew))))

;;; The header.

(defun adar-p (hebrew)
  "True for a day of Adar I or Adar II, the months a leap year doubles."
  (and (hebrew-leap-year (extract-year hebrew)) (member (extract-month hebrew) '(12 13))))

(defun year-note (view)
  "What the header says of the Hebrew year or years VIEW's month falls in,
and whether to mark it."
  (let ((years (if (hebrew-p view)
                   (list (view-year view))
                   (multiple-value-bind (first last) (month-span view)
                     (remove-duplicates (list (extract-year (hebrew-from-absolute first))
                                              (extract-year (hebrew-from-absolute last))))))))
    (values (format nil "~{~a~^ · ~}"
                    (loop :for year :in years
                          :collect (if (hebrew-leap-year year)
                                       (format nil "~d is a leap year: 13 months, with Adar I and Adar II" year)
                                       (format nil "~d is a common year: 12 months" year))))
            (some #'hebrew-leap-year years))))

(defun hebrew-span-label (view)
  "\"Heshvan – Kislev 5787\": the Hebrew months a Gregorian month spans."
  (multiple-value-bind (first last) (month-span view)
    (let ((a (hebrew-from-absolute first)) (b (hebrew-from-absolute last)))
      (flet ((name (h) (hebrew-month-name (extract-month h) (extract-year h))))
        (if (= (extract-year a) (extract-year b))
            (format nil "~a – ~a ~d" (name a) (name b) (extract-year b))
            (format nil "~a ~d – ~a ~d" (name a) (extract-year a) (name b) (extract-year b)))))))

(defun gregorian-span-label (view)
  "\"Oct – Nov 2026\": the Gregorian months a Hebrew month spans."
  (multiple-value-bind (first last) (month-span view)
    (let ((a (gregorian-from-absolute first)) (b (gregorian-from-absolute last)))
      (if (= (extract-year a) (extract-year b))
          (format nil "~a – ~a ~d" (aref *short-months* (extract-month a))
                  (aref *short-months* (extract-month b)) (extract-year b))
          (format nil "~a ~d – ~a ~d" (aref *short-months* (extract-month a)) (extract-year a)
                  (aref *short-months* (extract-month b)) (extract-year b))))))

(defun header (view today)
  "The month's name, the buttons that move it, and the year's note.
Returns the view to show next."
  (let ((next view)
        (months (months-of view)))
    (bolt:column (:id :calendar-header :gap 8 :cross-align :stretch)
      (bolt:row (:id :navigation :gap 8 :cross-align :center :fill t)
        (when (bolt:button "‹" :id :previous-month :style :secondary :tooltip "The month before")
          (setf next (step-month view -1)))
        (multiple-value-bind (index changed)
            (bolt:dropdown (mapcar (lambda (m) (month-name view m)) months)
                           (position (view-month view) months)
                           :id :month :width 130)
          (when changed
            (setf next (make-view (view-mode view) (nth index months) (view-year view)))))
        (when (bolt:button "«" :id :previous-year :style :secondary :tooltip "The year before")
          (setf next (step-year view -1)))
        (bolt:label (princ-to-string (view-year view)) :id :year :size 18)
        (when (bolt:button "»" :id :next-year :style :secondary :tooltip "The year after")
          (setf next (step-year view 1)))
        (when (bolt:button "›" :id :next-month :style :secondary :tooltip "The month after")
          (setf next (step-month view 1)))
        (bolt:label (if (hebrew-p view) (gregorian-span-label view) (hebrew-span-label view))
                    :id :span :color :dim-text)
        (bolt:spacer)
        (when (bolt:button "Today" :id :this-month :style :secondary)
          (setf next (view-for today (view-mode view)))))
      (bolt:row (:id :about :gap 12 :cross-align :center :fill t)
        (multiple-value-bind (note leap) (year-note view)
          (if leap
              (bolt:panel (:id :leap :all 6 :color (getf *tints* :leap) :radius 6)
                (bolt:label note :id :year-note :color (adar-color)))
              (bolt:label note :id :year-note :color :dim-text)))
        (bolt:spacer)
        (multiple-value-bind (index changed)
            (bolt:choice '("Hebrew months" "Gregorian months") (if (hebrew-p view) 0 1)
                         :id :mode :style :segmented)
          (declare (ignore index))
          (when changed (setf next (switch-mode view))))))
    next))

;;; The days.

(defun reading-summary (entry)
  "\"Seder 30\", \"Sedarim 54–55\", or the festivals' names."
  (let ((sedarim (timeline-entry-sedarim entry)))
    (cond (sedarim (format nil "~:[Seder~;Sedarim~] ~{~d~^–~}" (rest sedarim) sedarim))
          (t (format nil "~{~a~^, ~}" (mapcar #'car (timeline-entry-festivals entry)))))))

(defun day-cell (day view place today)
  "The cell of the absolute DAY, pressed as a whole.  True when it was
pressed.  A day of the weeks around the month shows only its number, dimmed,
and is not pressed."
  (let* ((hebrew (hebrew-from-absolute day))
         (gregorian (gregorian-from-absolute day))
         (number (princ-to-string (if (hebrew-p view) (extract-day hebrew) (extract-day gregorian))))
         (inside (multiple-value-bind (first last) (month-span view) (<= first day last)))
         (entry (and inside (reading-day-on day)))
         (kind (and entry (entry-kind entry)))
         (todayp (= day today)))
    (bolt:pressable (:id (list :day day) :all 6 :radius 6 :gap 3 :enabled inside
                     :color (getf *tints* (cond (kind kind) (inside :day) (t :around)))
                     ;; Today is ringed, and keeps the colour of what is read on it.
                     :border-color (and todayp :accent) :border-width 2
                     :tooltip (and inside
                                   (if entry
                                       (format nil "Show the readings: ~a" (reading-summary entry))
                                       "Show the next day's readings")))
      (bolt:row (:id :top :gap 6 :cross-align :center)
        (bolt:label number :id :number :size 16
                        :weight (if (or entry todayp) :bold :regular)
                        :color (cond (todayp :accent) (inside nil) (t :dim-text)))
        (when todayp
          (bolt:label "Today" :id :today :size 11 :weight :bold :color :accent)))
      (when inside
        ;; The other calendar's date.  By Gregorian months, a day of Adar I
        ;; or II is in the colour that marks them.
        (if (hebrew-p view)
            (bolt:label (format nil "~d ~a" (extract-day gregorian)
                                (aref *short-months* (extract-month gregorian)))
                        :id :other :size 11 :color :dim-text)
            (bolt:label (format nil "~d ~a" (extract-day hebrew)
                                (hebrew-month-name (extract-month hebrew) (extract-year hebrew)))
                        :id :other :size 11
                        :color (if (adar-p hebrew) (adar-color) :dim-text)))
        (when entry
          (bolt:paragraph (reading-summary entry) :id :reading :size 12))
        (when place
          (multiple-value-bind (candles after-nightfall) (evening-candles day place)
            (when candles
              (bolt:label (format nil "Candles ~:[~;after ~]~a" after-nightfall candles)
                          :id :candles :size 11 :color :dim-text)))
          (let ((havdalah (day-havdalah day place)))
            (when havdalah
              (bolt:label (format nil "Havdalah ~a" havdalah)
                          :id :havdalah :size 11 :color :dim-text))))))))

(defparameter *weekday-headings* '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Shabbat"))

(defun calendar-view (view place today)
  "Describe the calendar of VIEW, with the times at PLACE (none when NIL)
and TODAY (an absolute date) marked.  Returns the view to show next, and
the absolute day whose readings were asked for, if any."
  (let ((chosen nil) (next view))
    (bolt:column (:id :calendar :gap 10 :cross-align :stretch)
      (setf next (header view today))
      (bolt:grid (:id :weekdays :columns 7 :gap 4)
        (loop :for heading :in *weekday-headings*
              :for i :from 0
              :do (bolt:padding (:id i :left 6)
                    (bolt:label heading :id :heading :size 12 :color :dim-text))))
      (multiple-value-bind (first last) (month-span view)
        ;; Weeks from Sunday (absolute date 0 is a Sunday), every row as tall
        ;; as the tallest day.
        (bolt:grid (:id :days :columns 7 :gap 4 :row-heights :uniform)
          (loop :for day :from (- first (mod first 7))
                  :below (+ last (- 7 (mod last 7)))
                :do (when (day-cell day view place today)
                      (setf chosen day)))))
      (bolt:row (:id :legend :gap 10 :cross-align :center)
        (loop :for (kind text) :in '((:seder "Shabbat seder") (:pair "Two sedarim")
                                     (:festival "Festival on Shabbat") (:weekday "Weekday festival"))
              :do (bolt:panel (:id kind :all 4 :radius 4 :color (getf *tints* kind))
                    (bolt:label text :id :text :size 11)))
        (bolt:panel (:id :today-key :all 4 :radius 4 :color (getf *tints* :day)
                     :border-color :accent :border-width 2)
          (bolt:label "Today" :id :text :size 11))))
    (values next chosen)))
