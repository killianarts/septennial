;;;; overview.lisp --- Many cycles at a glance.
;;;;
;;;; Every Shabbat of a cycle as a small coloured mark, round 1 beside round
;;;; 2 and each seder's two marks joined, for as many cycles as are wanted
;;;; side by side.  The vertical axis is weeks since the round began, so
;;;; rounds and cycles line up week for week and a leap year shows as a
;;;; longer round.  Zooming and choosing cycles happen in the browser, so
;;;; the page carries every cycle it is given, computed here.

(uiop:define-package #:septennial/visualization/overview
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>)
  (:import-from #:calendar/utils
                #:extract-month
                #:extract-year)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:hebrew-from-absolute)
  (:import-from #:septennial/readings
                #:shemittah-seder)
  (:import-from #:septennial/festivals
                #:festival-reading)
  (:import-from #:septennial/chart
                #:*reference-cycle*
                #:cycle-start-year)
  (:import-from #:septennial/visualization/static
                #:*overview-css*
                #:*overview-script*
                #:*timeline-css*)
  (:import-from #:septennial/visualization/entries
                #:*overview-cycles*
                #:cycle-rounds)
  (:import-from #:septennial/visualization/labels
                #:gregorian-label
                #:hebrew-label
                #:json-string
                #:month-name)
  (:import-from #:septennial/visualization/page
                #:page
                #:colour-key
                #:cycle-name
                #:inline-script
                #:json-data
                #:timeline-file
                #:views
                #:write-html
                #:write-html-file)
  (:export #:format-overview-html
           #:overview-controls
           #:shown-cycles
           #:write-overview-html))

(in-package #:septennial/visualization/overview)

(defun write-overview-cycle (year stream &optional links)
  "One cycle as JSON: {y, src, page, r: [round, round], m: [months, months]}.
PAGE is the cycle's two-rounds timeline when LINKS, else empty.
A round is a list of [week, kind, what, date]; kind is 0 for a seder, 1 for
two, 2 for a festival; what is the seder numbers or festival names.  The
months list the week each Hebrew month begins."
  (let ((rounds (cycle-rounds year)))
    (format stream "{\"y\":~d,\"src\":~a,\"page\":~a,\"r\":[~{~a~^,~}],\"m\":[~{~a~^,~}]}"
            year (json-string (if (= year *reference-cycle*) "author" "generated"))
            (json-string (if links (timeline-file :rounds year) ""))
            (loop for shabbatot in rounds
                  for first = (first (first shabbatot))
                  collect (format nil "[~{~a~^,~}]"
                                  (loop for (day sedarim festivals) in shabbatot
                                        for hebrew = (hebrew-from-absolute day)
                                        collect (format nil "[~d,~d,~a,~a]"
                                                        (floor (- day first) 7)
                                                        (cond (festivals 2) ((cdr sedarim) 1) (t 0))
                                                        (json-string
                                                         (if festivals
                                                             (format nil "~{~a~^|~}" festivals)
                                                             (format nil "~{~d~^ ~}" sedarim)))
                                                        (json-string
                                                         (format nil "~a · ~a" (hebrew-label hebrew)
                                                                 (gregorian-label (gregorian-from-absolute day))))))))
            (loop for shabbatot in rounds
                  for first = (first (first shabbatot))
                  collect (format nil "[~{~a~^,~}]"
                                  (loop with previous = nil
                                        for (day) in shabbatot
                                        for hebrew = (hebrew-from-absolute day)
                                        for month = (list (extract-month hebrew) (extract-year hebrew))
                                        unless (equal month previous)
                                          collect (format nil "[~d,~a]" (floor (- day first) 7)
                                                          (json-string (format nil "~a ~d" (month-name hebrew)
                                                                               (extract-year hebrew))))
                                        do (setf previous month)))))))

(defun write-overview-json (years shown stream &optional links)
  (let ((festivals '()))
    (format stream "{\"shown\":[~{~d~^,~}],\"cycles\":[" shown)
    (loop for (year . more) on years
          do (write-overview-cycle year stream links)
             (dolist (round (cycle-rounds year))
               (dolist (shabbat round)
                 (dolist (name (third shabbat)) (pushnew name festivals :test #'string=))))
             (when more (format stream ",~%")))
    (format stream "],~%\"sedarim\":{~{~a~^,~}},~%\"festivals\":{~{~a~^,~}}}"
            (loop for n from 1 to 175
                  collect (format nil "\"~d\":~a" n
                                  (json-string (or (getf (shemittah-seder n) :verses) ""))))
            (loop for name in (reverse festivals)
                  collect (format nil "~a:~a" (json-string name)
                                  (json-string (or (festival-reading name) "")))))))

(defun shown-cycles (shown years)
  "The cycles of SHOWN, as first years, that are among YEARS, each once."
  (remove-duplicates (remove-if-not (lambda (y) (member y years))
                                    (mapcar #'cycle-start-year shown))
                     :from-end t))

(defun overview-controls (&key (min 2) (max 30) extra pager)
  "The sticky bar of zoom, from MIN to MAX, cycle choice and EXTRA controls;
with PAGER, the count of cycles in view and buttons to scroll through them."
  (</> (nav :class "controls"
         (div
           (label "Zoom "
             (input :id "zoom" :type "range" :min (princ-to-string min)
                    :max (princ-to-string max) :step "1")
             " "
             (span :id "zoom-value"))
           (button :id "fit" :type "button" "Fit to window")
           extra
           (span "Cycles")
           (div :id "cycles")
           (button :id "show-all" :type "button" "All")
           (button :id "show-none" :type "button" "None")
           (when pager
             (</> (span :id "pager" :hidden t
                    (span :id "pager-text")
                    (button :id "prev" :type "button" :aria-label "Scroll to earlier cycles" "‹")
                    (button :id "next" :type "button" :aria-label "Scroll to later cycles" "›"))))))))

(defun format-overview-html (&key (years *overview-cycles*)
                                  (shown (list *reference-cycle* (+ 7 *reference-cycle*)))
                                  (stream *standard-output*) links)
  "Write the overview of the cycles starting in YEARS to STREAM, showing
those in SHOWN at first.  With LINKS, link to the other pages."
  (let ((years (sort (remove-duplicates (mapcar #'cycle-start-year years)) #'<)))
    (write-html
     (</> (page :title "Septennial Torah cycles, overview"
                   :css (concatenate 'string *timeline-css* *overview-css*)
            (header
              (h1 "Septennial Torah cycles at a glance")
              (p :class "sub"
                (format nil "Every Shabbat of each cycle as one mark, round 1 beside round 2, with each seder's two readings joined. Rows count weeks from the start of the round, so rounds and cycles line up week for week. The ~a cycle is the author's chart; the others are built from it by the author's rules. Hover a mark for its readings, and to follow that seder through every cycle shown."
                        (cycle-name *reference-cycle*)))
              (colour-key :weekdays nil)
              (when links (views :overview)))
            (overview-controls :pager t)
            (div :class "stage-wrap" (main :id "stage"))
            (json-data "overview-data"
                       (with-output-to-string (out)
                         (write-overview-json years (shown-cycles shown years) out links)))
            (inline-script *overview-script*)))
     stream)
    years))

(defun write-overview-html (pathname &rest keys &key years shown links)
  "Write the overview to PATHNAME, and return PATHNAME.  See
FORMAT-OVERVIEW-HTML."
  (declare (ignore years shown links))
  (apply #'write-html-file pathname #'format-overview-html keys))
