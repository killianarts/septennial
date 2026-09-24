;;;; package.lisp --- The SHEMITTAH/VISUALIZATION package.
;;;;
;;;; Pages that show the septennial cycle: the author's chart rebuilt for
;;;; any cycle, the timelines, the calendar, and the overviews of many
;;;; cycles.  One package across the module's files, which share the
;;;; entries, the labels and the readings dialog.
;;;;
;;;;   static.lisp             the pages' stylesheets and scripts, from assets/
;;;;   entries.lisp            one entry per Shabbat or weekday festival
;;;;   labels.lisp             dates and names as the pages print them; JSON
;;;;   page.lisp               the page shell and the links between pages
;;;;   dialog.lisp             the dialog every card opens, and its readings
;;;;   chart.lisp              the chart, laid out as the author's
;;;;   timeline.lisp           all seven years, and the two rounds side by side
;;;;   calendar.lisp           a month grid for every month of the cycle
;;;;   overview.lisp           many cycles, a mark to a Shabbat
;;;;   calendar-overview.lisp  many cycles' calendars, a year to a row
;;;;   pages.lisp              every page, written to a directory
;;;;
;;;; The HTML is built with ALMIGHTY-HTML's </> and rendered with
;;;; RENDER-TO-STRING, which escapes all text and attribute values.  The
;;;; stylesheets, the scripts and the JSON the scripts read are the only
;;;; things passed through unescaped, with RAW!; JSON-STRING keeps the JSON
;;;; from closing its <script> early.

(uiop:define-package #:shemittah/visualization
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>
                #:define-component
                #:render-to-string)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute
                #:hebrew-month-name
                #:last-day-of-hebrew-month
                #:last-month-of-hebrew-year)
  (:import-from #:shemittah/readings
                #:shemittah-reading
                #:shemittah-seder
                #:torah-reading-seder)
  (:import-from #:shemittah/festivals
                #:festival-lectionary
                #:festival-reading
                #:festival-shabbat
                #:festival-shabbat-readings
                #:occasions-on
                #:weekday-festival
                #:weekday-festival-lectionary
                #:weekday-festival-reading)
  (:import-from #:shemittah/chart
                #:*reference-cycle*
                #:chart-next-start
                #:chart-opening
                #:chart-round-slots
                #:chart-rounds
                #:chart-slot-absolute
                #:chart-slot-festival
                #:chart-slot-hebrew-date
                #:chart-slot-occasions
                #:chart-slot-sedarim
                #:chart-start-year
                #:cycle-start-year
                #:round-end
                #:round-position
                #:round-start
                #:shemittah-chart)
  (:export #:format-chart-html
           #:write-chart-html
           #:timeline-entries
           #:weekday-entries
           #:timeline-entry
           #:timeline-entry-p
           #:timeline-entry-absolute
           #:timeline-entry-cycle
           #:timeline-entry-hebrew-date
           #:timeline-entry-gregorian-date
           #:timeline-entry-round
           #:timeline-entry-sedarim
           #:timeline-entry-festivals
           #:timeline-entry-occasions
           #:format-timeline-html
           #:write-timeline-html
           #:cycle-rounds
           #:format-overview-html
           #:write-overview-html
           #:format-calendar-overview-html
           #:write-calendar-overview-html
           #:*overview-cycles*
           #:write-timelines))
