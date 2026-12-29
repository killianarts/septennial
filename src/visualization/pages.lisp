;;;; pages.lisp --- The pages of one cycle, and every page written at once.

(uiop:define-package #:septennial/visualization/pages
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>)
  (:import-from #:septennial/chart
                #:*reference-cycle*
                #:cycle-start-year)
  (:import-from #:septennial/visualization/static
                #:*timeline-css*
                #:*weekday-toggle-script*)
  (:import-from #:septennial/visualization/entries
                #:*cycle-rounds-cache*
                #:*overview-cycles*
                #:timeline-entries
                #:timeline-entry-absolute
                #:weekday-entries)
  (:import-from #:septennial/visualization/page
                #:page
                #:cycle-name
                #:inline-script
                #:timeline-file
                #:write-html
                #:write-html-file)
  (:import-from #:septennial/visualization/dialog
                #:readings-dialog)
  (:import-from #:septennial/visualization/timeline
                #:cycle-timeline
                #:page-header
                #:rounds-timeline)
  (:import-from #:septennial/visualization/calendar
                #:calendar-layout)
  (:import-from #:septennial/visualization/overview
                #:write-overview-html)
  (:import-from #:septennial/visualization/calendar-overview
                #:write-calendar-overview-html)
  (:export #:format-timeline-html
           #:write-timeline-html
           #:write-timelines))

(in-package #:septennial/visualization/pages)

(defun format-timeline-html (&key (layout :cycle) (stream *standard-output*) links
                               (year *reference-cycle*) cycles)
  "Write the timeline of the cycle containing YEAR to STREAM as an HTML page.
LAYOUT is :CYCLE, all seven years in one timeline; :ROUNDS, the two
3½-year rounds side by side; or :CALENDAR, a grid for every month.  With
LINKS, the page links to the others WRITE-TIMELINES writes, and offers a
menu of the CYCLES it wrote."
  (let* ((year (cycle-start-year year))
         (entries (merge 'list (timeline-entries year) (weekday-entries year) #'<
                         :key #'timeline-entry-absolute))
         (title (format nil "Septennial Torah cycle ~a~@[~a~]"
                        (cycle-name year)
                        (case layout
                          (:rounds ", round by round")
                          (:calendar ", month by month")))))
    (write-html
     (</> (page :title title :css *timeline-css*
            (page-header title entries layout links cycles)
            (ecase layout
              (:cycle (cycle-timeline entries))
              (:rounds (rounds-timeline entries))
              (:calendar (calendar-layout entries)))
            (readings-dialog entries)
            (inline-script *weekday-toggle-script*)))
     stream)
    layout))

(defun write-timeline-html (pathname &rest keys &key layout links year cycles)
  "Write a timeline to PATHNAME, and return PATHNAME.  See
FORMAT-TIMELINE-HTML."
  (declare (ignore layout links year cycles))
  (apply #'write-html-file pathname #'format-timeline-html keys))

(defun write-timelines (directory &key (years *overview-cycles*))
  "Write into DIRECTORY the timelines and calendar of every cycle in YEARS,
and the two overviews of them all, each page linking to the others.  The
author's cycle is always among them.  Returns the pathnames."
  (ensure-directories-exist directory)
  (let* ((*cycle-rounds-cache* (make-hash-table))
         (cycles (sort (remove-duplicates
                        (cons *reference-cycle* (mapcar #'cycle-start-year years)))
                       #'<)))
    (flet ((file (layout year) (merge-pathnames (timeline-file layout year) directory)))
      (append
       (loop for year in cycles
             append (loop for layout in '(:cycle :rounds :calendar)
                          collect (write-timeline-html (file layout year)
                                                       :layout layout :year year
                                                       :links t :cycles cycles)))
       (list (write-overview-html (file :overview *reference-cycle*)
                                  :years cycles :links t)
             (write-calendar-overview-html (file :calendar-overview *reference-cycle*)
                                           :years cycles :links t))))))
