;;;; page.lisp --- The page shell, and the links between pages.
;;;;
;;;; Inside </>, a form whose head names an HTML tag -- SCRIPT, LEGEND,
;;;; LABEL, TITLE ... -- becomes that tag, so no function here is named for
;;;; one.

(uiop:define-package #:shemittah/visualization/page
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>
                #:define-component
                #:render-to-string)
  (:import-from #:shemittah/chart
                #:*reference-cycle*)
  (:export #:ac-page
           #:colour-key
           #:cycle-name
           #:inline-script
           #:json-data
           #:timeline-file
           #:views
           #:write-html
           #:write-html-file))

(in-package #:shemittah/visualization/page)

(define-component ac-page (&key title css children)
  "A whole HTML page titled TITLE, styled by CSS, with CHILDREN its body."
  (</> (html :lang "en"
         (head
           (meta :charset "utf-8")
           (meta :name "viewport" :content "width=device-width, initial-scale=1")
           (title title)
           (style (raw! css)))
         (body children))))

(defun inline-script (js)
  "A <script> element running JS."
  (</> (script (raw! js))))

(defun json-data (id json)
  "A <script> element carrying the JSON text JSON, for a script to read by ID."
  (</> (script :type "application/json" :id id (raw! json))))

(defun write-html (element stream)
  "Render ELEMENT to STREAM."
  (write-string (render-to-string element) stream))

(defun write-html-file (pathname function &rest arguments)
  "Call FUNCTION with ARGUMENTS and :STREAM open on PATHNAME, and return
PATHNAME."
  (with-open-file (out pathname :direction :output :if-exists :supersede
                                :external-format :utf-8)
    (apply function :stream out arguments))
  pathname)

;;; The pages WRITE-TIMELINES writes, and the links between them.

(defparameter *view-pages*
  '((:cycle "All seven years" "timeline-seven-years.html")
    (:rounds "Two rounds side by side" "timeline-two-rounds.html")
    (:calendar "Calendar" "timeline-calendar.html")
    (:overview "Overview of many cycles" "timeline-overview.html")
    (:calendar-overview "Calendars of many cycles" "timeline-calendar-overview.html"))
  "The pages WRITE-TIMELINES writes: layout, name and file.")

(defun overview-layout-p (layout)
  "True for the pages that show many cycles, of which there is one each."
  (member layout '(:overview :calendar-overview)))

(defun timeline-file (layout year)
  "File name of LAYOUT's page for the cycle starting YEAR.  The author's
cycle keeps the plain names; every other cycle's carry its first year."
  (let ((file (third (assoc layout *view-pages*))))
    (if (or (overview-layout-p layout) (= year *reference-cycle*))
        file
        (format nil "~a-~d.html" (subseq file 0 (- (length file) 5)) year))))

(defun cycle-name (year)
  "\"5783–5789\"."
  (format nil "~d–~d" year (+ year 6)))

(defun views (layout &optional (cycle *reference-cycle*) cycles)
  "Links to the other pages -- the timelines of CYCLE -- with LAYOUT's own
name in bold.  With CYCLES, a menu to show LAYOUT for any of them."
  (</> (p :class "views"
         (loop for (own name) in *view-pages*
               for first = t then nil
               unless first collect " · "
               collect (if (eq own layout)
                           (</> (b name))
                           (</> (a :href (timeline-file own cycle) name))))
         (when (and cycles (not (overview-layout-p layout)))
           (</> (label :class "pick" "Cycle "
                  (select :id "cycle-pick" :onchange "location.href = this.value"
                    (loop for year in cycles
                          collect (</> (option :value (timeline-file layout year)
                                               :selected (= year cycle)
                                         (format nil "~a~:[~; (author's chart)~]"
                                                 (cycle-name year)
                                                 (= year *reference-cycle*))))))))))))

(defun colour-key (&key (weekdays t))
  "The key to the colours, and with WEEKDAYS the weekday festivals' toggle."
  (</> (p :class "legend"
         (span :class "key seder" "Seder")
         (span :class "key pair" "Two sedarim read together")
         (span :class "key festival" "Festival reading in place of the seder")
         (when weekdays
           (</> (<> (span :class "key weekday" "Weekday festival reading; the seder is not moved")
                    (label :class "toggle"
                      (input :type "checkbox" :id "show-weekdays" :checked t)
                      " Show weekday festivals")))))))
