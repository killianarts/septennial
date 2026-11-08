;;;; calendar-overview.lisp --- Many cycles' calendars, zoomed out.
;;;;
;;;; Each year of a cycle is one row of thirteen small month grids, Tishri
;;;; to Elul with a place for Adar II, and every day a coloured square.
;;;; Rows are grouped by cycle, or by year of the cycle so that year 1 of
;;;; every cycle shown sits together.  Like the overview, the page carries
;;;; every cycle and draws in the browser.

(uiop:define-package #:shemittah/visualization/calendar-overview
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:last-day-of-hebrew-month)
  (:import-from #:shemittah/readings
                #:shemittah-seder)
  (:import-from #:shemittah/festivals
                #:festival-reading
                #:weekday-festival-reading)
  (:import-from #:shemittah/chart
                #:*reference-cycle*
                #:cycle-start-year)
  (:import-from #:shemittah/visualization/static
                #:*calendar-overview-css*
                #:*calendar-overview-script*
                #:*overview-css*
                #:*timeline-css*
                #:*weekday-toggle-script*)
  (:import-from #:shemittah/visualization/entries
                #:*overview-cycles*
                #:entry-kind
                #:timeline-entries
                #:timeline-entry-absolute
                #:timeline-entry-festivals
                #:timeline-entry-gregorian-date
                #:timeline-entry-hebrew-date
                #:timeline-entry-sedarim
                #:weekday-entries)
  (:import-from #:shemittah/visualization/labels
                #:gregorian-label
                #:hebrew-label
                #:hebrew-months
                #:json-string
                #:month-name
                #:month-slot
                #:weekday-name
                #:year-label)
  (:import-from #:shemittah/visualization/page
                #:ac-page
                #:colour-key
                #:cycle-name
                #:inline-script
                #:json-data
                #:timeline-file
                #:views
                #:write-html
                #:write-html-file)
  (:import-from #:shemittah/visualization/overview
                #:overview-controls
                #:shown-cycles)
  (:export #:format-calendar-overview-html
           #:write-calendar-overview-html))

(in-package #:shemittah/visualization/calendar-overview)

(defun write-calendar-overview-cycle (year stream &optional links)
  "One cycle as JSON: {y, src, page, years, e}.  PAGE is the cycle's
calendar when LINKS, else empty.  Each of YEARS is {y, label, m}, M its
months as [slot, name, first day, length].  E is every day with a reading,
as [day, kind, what, date]: kind 0 for a seder, 1 for two, 2 for a
festival Shabbat, 3 for a weekday festival; what is the seder numbers or
festival names."
  (let ((entries (merge 'list (timeline-entries year) (weekday-entries year) #'<
                        :key #'timeline-entry-absolute)))
    (format stream "{\"y\":~d,\"src\":~a,\"page\":~a,\"years\":[~{~a~^,~}],~%\"e\":[~{~a~^,~}]}"
            year (json-string (if (= year *reference-cycle*) "author" "generated"))
            (json-string (if links (timeline-file :calendar year) ""))
            (loop for y from year repeat 7
                  collect (format nil "{\"y\":~d,\"label\":~a,\"m\":[~{~a~^,~}]}"
                                  y (json-string (year-label y year))
                                  (loop for month in (hebrew-months y)
                                        collect (format nil "[~d,~a,~d,~d]"
                                                        (month-slot month)
                                                        (json-string (month-name (list month 1 y)))
                                                        (absolute-from-hebrew (list month 1 y))
                                                        (last-day-of-hebrew-month month y)))))
            (loop for entry in entries
                  collect (format nil "[~d,~d,~a,~a]"
                                  (timeline-entry-absolute entry)
                                  (ecase (entry-kind entry) (:seder 0) (:pair 1) (:festival 2) (:weekday 3))
                                  (json-string
                                   (if (timeline-entry-festivals entry)
                                       (format nil "~{~a~^|~}" (mapcar #'car (timeline-entry-festivals entry)))
                                       (format nil "~{~d~^ ~}" (timeline-entry-sedarim entry))))
                                  (json-string
                                   (format nil "~@[~a, ~]~a · ~a" (weekday-name entry)
                                           (hebrew-label (timeline-entry-hebrew-date entry))
                                           (gregorian-label (timeline-entry-gregorian-date entry)))))))))

(defun write-calendar-overview-json (years shown stream &optional links)
  (let ((festivals '()) (weekdays '()))
    (format stream "{\"shown\":[~{~d~^,~}],\"cycles\":[" shown)
    (loop for (year . more) on years
          do (write-calendar-overview-cycle year stream links)
             (dolist (entry (timeline-entries year))
               (dolist (f (timeline-entry-festivals entry)) (pushnew (car f) festivals :test #'string=)))
             (dolist (entry (weekday-entries year))
               (dolist (f (timeline-entry-festivals entry)) (pushnew (car f) weekdays :test #'string=)))
             (when more (format stream ",~%")))
    (format stream "],~%\"sedarim\":{~{~a~^,~}},~%\"festivals\":{~{~a~^,~}},~%\"weekdays\":{~{~a~^,~}}}"
            (loop for n from 1 to 175
                  collect (format nil "\"~d\":~a" n
                                  (json-string (or (getf (shemittah-seder n) :verses) ""))))
            (loop for name in (reverse festivals)
                  collect (format nil "~a:~a" (json-string name)
                                  (json-string (or (festival-reading name) ""))))
            (loop for name in (reverse weekdays)
                  collect (format nil "~a:~a" (json-string name)
                                  (json-string (or (weekday-festival-reading name) "")))))))

(defun format-calendar-overview-html (&key (years *overview-cycles*)
                                           (shown (list *reference-cycle* (+ 7 *reference-cycle*)))
                                           (stream *standard-output*) links)
  "Write the calendar overview of the cycles starting in YEARS to STREAM,
showing those in SHOWN at first.  With LINKS, link to the other pages, and
each day to its cycle's calendar."
  (let ((years (sort (remove-duplicates (mapcar #'cycle-start-year years)) #'<)))
    (write-html
     (</> (ac-page :title "Septennial Torah cycles, calendars"
                   :css (concatenate 'string *timeline-css* *overview-css*
                                     *calendar-overview-css*)
            (header
              (h1 "Septennial Torah cycles, calendar by calendar")
              (p :class "sub"
                (format nil "Each year of a cycle as one row of Hebrew months, Tishri to Elul, every day a square in its week, Shabbat last. Group the rows by cycle, or by year of the cycle to set the same year of every cycle side by side. The ~a cycle is the author's chart; the others are built from it by the author's rules. Hover a square for its readings, and to follow that seder through every cycle shown; click it to open the day in its cycle's calendar."
                        (cycle-name *reference-cycle*)))
              (colour-key)
              (when links (views :calendar-overview)))
            (overview-controls
             :min 3 :max 24
             :extra (</> (<> (span "Group by")
                             (span :class "seg"
                               (button :type "button" :data-by "cycle" "Cycle")
                               (button :type "button" :data-by "year" "Year of cycle")))))
            (main :id "stage" :class "cal")
            (json-data "calendar-overview-data"
                       (with-output-to-string (out)
                         (write-calendar-overview-json years (shown-cycles shown years)
                                                       out links)))
            (inline-script *calendar-overview-script*)
            (inline-script *weekday-toggle-script*)))
     stream)
    years))

(defun write-calendar-overview-html (pathname &rest keys &key years shown links)
  "Write the calendar overview to PATHNAME, and return PATHNAME.  See
FORMAT-CALENDAR-OVERVIEW-HTML."
  (declare (ignore years shown links))
  (apply #'write-html-file pathname #'format-calendar-overview-html keys))
