;;;; package.lisp --- The SEPTENNIAL/VISUALIZATION facade package.
;;;;
;;;; Pages that show the septennial cycle: the author's chart rebuilt for
;;;; any cycle, the timelines, the calendar, and the overviews of many
;;;; cycles.  Each file is its own package, SEPTENNIAL/VISUALIZATION/ and the
;;;; file's name, importing what it uses from the files before it:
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
;;;; RENDER-TO-STREAM, which escapes all text and attribute values.  The
;;;; stylesheets, the scripts and the JSON the scripts read are the only
;;;; things passed through unescaped, with RAW!; JSON-STRING keeps the JSON
;;;; from closing its <script> early.
;;;;
;;;; This package exports only what a caller needs: the entries, and the
;;;; functions that write each page.  Unlike the CALENDAR and SEPTENNIAL
;;;; facades it does not re-export its sub-packages whole, since most of
;;;; what they export is shared only between the files.  It must be loaded
;;;; last.

(uiop:define-package #:septennial/visualization
  (:use #:cl)
  (:import-from #:septennial/visualization/entries
                #:*overview-cycles*
                #:cycle-rounds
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
                #:weekday-entries)
  (:import-from #:septennial/visualization/chart
                #:format-chart-html
                #:write-chart-html)
  (:import-from #:septennial/visualization/overview
                #:format-overview-html
                #:write-overview-html)
  (:import-from #:septennial/visualization/calendar-overview
                #:format-calendar-overview-html
                #:write-calendar-overview-html)
  (:import-from #:septennial/visualization/pages
                #:format-timeline-html
                #:write-timeline-html
                #:write-timelines)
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
