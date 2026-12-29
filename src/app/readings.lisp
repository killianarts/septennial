;;;; readings.lisp --- The window: the readings of a day, finding a day, and
;;;; the calendar.
;;;;
;;;; It opens on the next Shabbat or festival from today.  Two fields take a
;;;; Hebrew or a Gregorian date, show it converted to the other calendar as
;;;; it is typed, and on Return or their button show the readings of that
;;;; day, or of the next day that has some.  Previous and Next step from one
;;;; reading day to the next.  The Calendar shows a month at a time, by
;;;; Hebrew or Gregorian months; a reading day's number there shows its
;;;; readings.  Candle lighting and havdalah are for the place chosen with
;;;; Location..., which is remembered.
;;;;
;;;; From a REPL that can open a window (Sly or SLIME on SBCL), started in
;;;; the project root:
;;;;   (load "scripts/registry.lisp")
;;;;   (asdf:load-system "septennial-app")
;;;;   (septennial-app:open-readings)
;;;; As a program:
;;;;   sbcl --load scripts/readings-app.lisp

(uiop:define-package #:septennial-app
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
  (:import-from #:septennial/readings
                #:shemittah-seder)
  (:import-from #:septennial/festivals
                #:festival-lectionary
                #:festival-prophets
                #:occasion-haftarah
                #:weekday-festival-lectionary)
  (:import-from #:septennial/visualization/entries
                #:timeline-entry-absolute
                #:timeline-entry-cycle
                #:timeline-entry-festivals
                #:timeline-entry-occasions
                #:timeline-entry-round
                #:timeline-entry-sedarim
                #:weekday-p)
  (:import-from #:septennial-app/dates
                #:date-error
                #:date-error-message
                #:day-label
                #:gregorian-day-label
                #:hebrew-day-label
                #:parse-gregorian-date
                #:parse-hebrew-date
                #:today
                #:weekday)
  (:import-from #:septennial-app/days
                #:reading-day-after
                #:reading-day-before
                #:reading-day-on-or-after)
  (:import-from #:septennial-app/places
                #:default-place
                #:place-label
                #:place-minutes
                #:save-place)
  (:import-from #:septennial-app/times
                #:observance-times)
  (:import-from #:septennial-app/calendar
                #:calendar-view
                #:dark-theme-p
                #:view-for
                #:view-mode)
  (:import-from #:septennial-app/location
                #:location-dialog
                #:make-picker)
  (:export #:make-readings-app
           #:open-readings
           #:run-readings))

(in-package #:septennial-app)

(defun problem-color ()
  "Red for error messages, legible on light and dark themes."
  (if (dark-theme-p) "#f07167" "#b3261e"))

;;; What a day's readings look like.

(defun present-p (text)
  (and text (plusp (length text))))

(defun field (caption text id)
  "TEXT under a small CAPTION, when there is any TEXT."
  (when (present-p text)
    (bolt:column (:id id :gap 2 :cross-align :stretch)
                 (bolt:label caption :id :caption :size 12 :color :dim-text)
                 (bolt:paragraph text :id :text :selectable t))))

(defparameter *seder-fields*
  '((:verses "Torah")
    (:psalms "Psalms")
    (:prophets "Prophets")
    (:peshat "Peshat: Mishnah of Mark, 1–2 Peter & Jude")
    (:luke "Tosefta of Luke")
    (:remes "Remes: Gemara of Acts, Romans & James")
    (:matthew "Matthew")
    (:john "John"))
  "The readings of a seder, as the chart's columns name them.")

(defun summary-lines (summary)
  "The seder table's summary, \"· A – Genesis 1:1 · B – ...\", one part a line."
  (loop :with start = 0
        :for dot = (position #\· summary :start start)
        :for part = (string-trim " " (subseq summary start dot))
        :when (plusp (length part)) :collect part
          :while dot
        :do (setf start (1+ dot))))

(defun seder-block (n)
  (let ((seder (shemittah-seder n)))
    (bolt:panel (:id (list :seder n) :all 16)
                (bolt:column (:gap 10 :cross-align :stretch)
                             (bolt:row (:id :head :gap 14 :cross-align :center)
                                       (bolt:label (format nil "Seder ~d" n) :id :number :size 18)
                                       (bolt:label (or (getf seder :title) "") :id :title :size 20 :selectable t))
                             (loop :for (key caption) :in *seder-fields*
                                   :do (field caption (getf seder key) key))
                             (let ((lines (summary-lines (or (getf seder :summary) ""))))
                               (when lines
                                 (bolt:column (:id :summary :gap 2 :cross-align :stretch)
                                              (bolt:label "Summary" :id :caption :size 12 :color :dim-text)
                                              (loop :for line :in lines
                                                    :for i :from 0
                                                    :do (bolt:paragraph line :id (list :line i) :selectable t)))))))))

(defun join (strings separator)
  (format nil (concatenate 'string "~{~a~^" separator "~}") (remove-if-not #'present-p strings)))

(defun reference-p (text)
  "True when TEXT starts as a reference does, \"Numbers 7:30\" or \"Song of
Songs 1:1\": no more than three words before its first number.  The
lectionary puts a sentence in the Torah's place now and then."
  (let ((digit (position-if #'digit-char-p text)))
    (and digit
         (<= (length (uiop:split-string (string-trim " " (subseq text 0 digit)))) 3))))

(defun festival-block (name reading weekday)
  "The festival NAME: each of its lectionary entries, or READING, its Torah,
when the lectionary has none."
  (let ((entries (if weekday (weekday-festival-lectionary name) (festival-lectionary name))))
    (bolt:panel (:id (list :festival name) :all 16)
                (bolt:column (:gap 12 :cross-align :stretch)
                             (bolt:label name :id :name :size 18)
                             (if (null entries)
                                 (field "Torah" reading :torah)
                                 (loop :for entry :in entries
                                       :for previous = nil :then occasion
                                       :for occasion = (getf entry :occasion)
                                       :for torah = (getf entry :torah)
                                       :for i :from 0
                                       :do (bolt:column (:id (list :entry i) :gap 8 :cross-align :stretch)
                                                        (when (and (rest entries) (not (equal occasion previous)))
                                                          (bolt:label occasion :id :occasion :size 14 :color :dim-text))
                                                        ;; Some entries carry a note where the Torah goes.
                                                        (field (if (reference-p torah) "Torah" "Note") torah :torah)
                                                        (field "Aliyot" (join (getf entry :aliyot) "; ") :aliyot)
                                                        (field "Maftir" (getf entry :maftir) :maftir)
                                                        (field "Psalms" (getf entry :psalms) :psalms)
                                                        (field "Haftarah" (join (getf entry :haftarah) "  ·  ") :haftarah))))
                             (unless weekday
                               (let ((prophets (festival-prophets name)))
                                 (when (and (present-p prophets) (null entries))
                                   (field "Haftarah" prophets :prophets))))))))

(defun day-title (entry)
  (let ((names (mapcar #'car (timeline-entry-festivals entry))))
    (cond ((weekday-p entry) (join names " · "))
          (names (format nil "Shabbat · ~a" (join names " · ")))
          (t "Shabbat"))))

(defun day-context (entry)
  (let ((cycle (timeline-entry-cycle entry)))
    (format nil "Cycle ~d–~d, round ~d~{ · ~a~}"
            cycle (+ cycle 6) (timeline-entry-round entry)
            (timeline-entry-occasions entry))))

(defun time-card (id caption time day note)
  "One of the day's times, with the day it falls on under it."
  (bolt:column (:id id :gap 3 :flex 1 :cross-align :stretch)
               (bolt:label caption :id :caption :size 12 :color :dim-text)
               (bolt:label time :id :time :size 28 :weight :bold :selectable t)
               (bolt:label day :id :day :size 14)
               (when note
                 (bolt:label note :id :how :size 12 :color :dim-text))))

(defun day-heading (entry place)
  "The day in a panel of its own: what it is, its dates, and, on a rest day,
when its candles are lit and when havdalah is made at PLACE."
  (let* ((absolute (timeline-entry-absolute entry))
         (times (observance-times absolute place)))
    (bolt:panel (:id :occasion :all 18)
                (bolt:column (:gap 12 :cross-align :stretch)
                             (bolt:column (:id :title-group :gap 4 :cross-align :stretch)
                                          (bolt:label (day-title entry) :id :day-title :size 26 :weight :bold)
                                          (bolt:label (day-label absolute) :id :day-date :size 16 :color :dim-text :selectable t))
                             (when times
                               (bolt:divider :color '(:text :alpha 0.14))
                               (bolt:row (:id :times :gap 18 :fill t :cross-align :stretch)
                                         (time-card :candles "Candle lighting" (getf times :candles) (getf times :candles-day)
                                                    (if (getf times :after-nightfall)
                                                        "After nightfall, from an existing flame"
                                                        (format nil "~d minutes before sunset" (place-minutes place))))
                                         (bolt:divider :direction :vertical :color '(:text :alpha 0.14))
                                         (time-card :havdalah "Havdalah" (getf times :havdalah) (getf times :havdalah-day)
                                                    "Nightfall: the sun 8.5° below the horizon")))
                             (bolt:divider :color '(:text :alpha 0.14))
                             (bolt:column (:id :meta :gap 3 :cross-align :stretch)
                                          (when times
                                            (bolt:label (format nil "Times for ~a" (place-label place)) :id :day-place
                                                                                                        :size 12 :color :dim-text))
                                          (bolt:paragraph (day-context entry) :id :day-context :size 13 :color :dim-text))))))

(defun day-readings (entry place)
  "Everything read on ENTRY's day, under the day itself."
  (let ((festivals (timeline-entry-festivals entry))
        (sedarim (timeline-entry-sedarim entry)))
    (bolt:column (:id :day :gap 14 :cross-align :stretch)
                 (day-heading entry place)
                 (cond (festivals
                        (loop :for (name . reading) :in festivals
                              :do (festival-block name reading (weekday-p entry))))
                       (sedarim
                        (dolist (n sedarim) (seder-block n))
                        ;; Shabbatot such as Shuvah keep the seder and change its haftarah.
                        (let* ((prophets (or (getf (shemittah-seder (car (last sedarim))) :prophets) ""))
                               (swaps (loop :for name :in (timeline-entry-occasions entry)
                                            :for text = (occasion-haftarah name)
                                            ;; As the chart does, leave out one the
                                            ;; seder's Prophets already carries.
                                            :when (and text (not (search (subseq text 0 (position #\; text))
                                                                         prophets)))
                                              :collect (cons name text))))
                          (when swaps
                            (bolt:panel (:id :occasion-haftarot :all 16)
                                        (bolt:column (:gap 10 :cross-align :stretch)
                                                     (loop :for (name . text) :in swaps
                                                           :do (field (format nil "Haftarah for ~a" name) text name)))))))
                       (t (bolt:label "The table has no reading for this day." :id :none :color :dim-text))))))

;;; Finding a day.

(defun converted (text parse other-label)
  "What the search field holding TEXT shows under it: the date in the other
calendar, or why it is not a date.  Second value true when it is invalid;
third the absolute date, when it is one."
  (if (zerop (length (string-trim " " text)))
      (values nil nil nil)
      (handler-case
          (let ((absolute (funcall parse text)))
            (values (format nil "= ~a ~a" (weekday absolute) (funcall other-label absolute))
                    nil absolute))
        (date-error (condition) (values (date-error-message condition) t nil)))))

(defun ids (prefix &rest suffixes)
  "Keywords PREFIX-SUFFIX, one for each of SUFFIXES."
  (values-list (loop :for suffix :in suffixes
                     :collect (intern (format nil "~a-~a" prefix suffix) :keyword))))

(defun date-search (title prefix text hint parse other-label)
  "A panel with a field for a date, its widgets' ids starting with PREFIX
(:HEBREW-FIELD, :HEBREW-SHOW ...), so that each is unique in the window.
Returns the text now, and the absolute date to show when it is asked for
(Return or the button) and is a date."
  (multiple-value-bind (panel-id label-id field-id show-id converted-id)
      (ids prefix "SEARCH" "LABEL" "FIELD" "SHOW" "CONVERTED")
    (let ((invalid (nth-value 1 (converted text parse other-label)))
          asked absolute)
      (bolt:panel (:id panel-id :all 14 :flex 1)
                  (bolt:column (:gap 8 :cross-align :stretch)
                               (bolt:label title :id label-id :size 15)
                               (bolt:row (:id :entry :gap 8 :cross-align :center)
                                         (multiple-value-bind (now changed returned) (bolt:text-field text :id field-id :labelled-by label-id
                                                                                                           :width 210 :invalid invalid)
                                           (when changed (setf text now))
                                           ;; Parsed after the field has given the text back, so that
                                           ;; the button and the line under it follow this frame's typing.
                                           (multiple-value-bind (message bad date) (converted text parse other-label)
                                             (declare (ignore bad))
                                             (setf absolute date
                                                   asked (or (bolt:button "Show" :id show-id :enabled (and date t)) returned)
                                                   hint (or message hint)))))
                               (bolt:label hint :id converted-id :size 13 :color :dim-text :live t)))
      (values text (and asked absolute)))))

(defun make-readings-app ()
  (bolt:session-let ((entry (handler-case (reading-day-on-or-after (today))
                              (date-error () nil)))
                     (note (format nil "The next Shabbat or festival from today, ~a."
                                   (gregorian-day-label (today))))
                     (problem nil)
                     (hebrew "")
                     (gregorian "")
                     (tab 0)
                     (view (view-for (today)))
                     (place (default-place))
                     (choosing nil)
                     (picker nil))
                    (lambda ()
                      (flet ((go-to (step)
                               ;; STEP returns the entry to show and the note to show over
                               ;; it.  A date outside the covered cycles is a message, not a
                               ;; crash.
                               (handler-case (multiple-value-bind (found note-text) (funcall step)
                                               (setf entry found note note-text problem nil))
                                 (date-error (condition) (setf problem (date-error-message condition)))))
                             (show-date (absolute)
                               (lambda ()
                                 (let ((found (reading-day-on-or-after absolute)))
                                   (values found
                                           (unless (= absolute (timeline-entry-absolute found))
                                             (format nil "Nothing is read on ~a; this is the next reading day."
                                                     (day-label absolute))))))))
                        (bolt:padding (:all 20 :flex 1)
                                      (bolt:column (:gap 14 :fill t :flex 1 :cross-align :stretch)
                                                   (bolt:row (:id :top :gap 12 :cross-align :center :fill t)
                                                             (multiple-value-bind (index changed) (bolt:choice '("Readings" "Calendar") tab :id :tab
                                                                                                                                            :style :segmented)
                                                               (when changed
                                                                 (setf tab index)
                                                                 ;; The calendar opens on the month of the day being read.
                                                                 (when (and (= index 1) entry)
                                                                   (setf view (view-for (timeline-entry-absolute entry)
                                                                                        (view-mode view))))))
                                                             (bolt:spacer)
                                                             (bolt:label (place-label place) :id :place :color :dim-text)
                                                             (when (bolt:button "Location…" :id :change-location :style :secondary)
                                                               (setf picker (make-picker place) choosing t)))
                                                   (if (= tab 0)
                                                       (progn
                                                         (bolt:row (:id :search :gap 14 :fill t)
                                                                   (multiple-value-bind (text absolute)
                                                                       (date-search "Hebrew date" "HEBREW" hebrew "e.g. 15 Tishri 5787, 14 Adar II 5787"
                                                                                    #'parse-hebrew-date #'gregorian-day-label)
                                                                     (setf hebrew text)
                                                                     (when absolute (go-to (show-date absolute))))
                                                                   (multiple-value-bind (text absolute)
                                                                       (date-search "Gregorian date" "GREGORIAN" gregorian "e.g. 2026-11-07, 11/7/2026, 7 Nov 2026"
                                                                                    #'parse-gregorian-date #'hebrew-day-label)
                                                                     (setf gregorian text)
                                                                     (when absolute (go-to (show-date absolute)))))
                                                         (bolt:row (:id :nav :gap 8 :cross-align :center)
                                                                   (when (and (bolt:button "‹ Previous" :id :previous :style :secondary :enabled (and entry t)) entry)
                                                                     (go-to (lambda () (reading-day-before entry))))
                                                                   (when (bolt:button "Next Shabbat or festival" :id :upcoming :style :secondary)
                                                                     (let ((today (today)))
                                                                       (go-to (lambda ()
                                                                                (values (reading-day-on-or-after today)
                                                                                        (format nil "The next Shabbat or festival from today, ~a."
                                                                                                (gregorian-day-label today)))))))
                                                                   (when (and (bolt:button "Next ›" :id :next :style :secondary :enabled (and entry t)) entry)
                                                                     (go-to (lambda () (reading-day-after entry)))))
                                                         (when problem
                                                           (bolt:paragraph problem :id :problem :color (problem-color) :live t))
                                                         (when note
                                                           (bolt:paragraph note :id :note :color :dim-text :live t))
                                                         ;; Keyed by the day, so that a new day is shown from its top.
                                                         (bolt:scroll (:id (list :readings (and entry (timeline-entry-absolute entry))) :flex 1 :cross-align :stretch)
                                                                      (if entry
                                                                          (day-readings entry place)
                                                                          (bolt:label "Today is outside the cycles covered." :id :none :color :dim-text))))
                                                       (bolt:scroll (:id :calendar-scroll :flex 1 :cross-align :stretch)
                                                                    (multiple-value-bind (next chosen) (calendar-view view place (today))
                                                                      (setf view next)
                                                                      (when chosen
                                                                        (go-to (show-date chosen))
                                                                        (setf tab 0)))))
                                                   (multiple-value-bind (chosen closed) (location-dialog (or picker (make-picker place)) choosing)
                                                     (when chosen
                                                       (setf place chosen)
                                                       (ignore-errors (save-place chosen)))
                                                     (when closed
                                                       (setf choosing nil)))))))))

(defun open-readings ()
  "Open the window from a REPL that can (Sly or SLIME on SBCL), and return."
  (bolt:open-app 'make-readings-app :title "Septennial cycle readings" :width 900 :height 940))

(defun run-readings ()
  "Open the window on the main thread; closing it ends the process."
  (bolt:run-app 'make-readings-app :title "Septennial cycle readings" :width 900 :height 940))
