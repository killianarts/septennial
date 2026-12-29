;;;; static.lisp --- The pages' stylesheets and scripts.
;;;;
;;;; Kept as plain .css and .js files under assets/, so they can be edited as
;;;; what they are, and read in when the system loads.  Every page carries
;;;; its own copy inline, so a page is a single file that opens anywhere.

(uiop:define-package #:septennial/visualization/static
  (:use #:cl)
  (:export #:*calendar-overview-css*
           #:*calendar-overview-script*
           #:*chart-css*
           #:*links-script*
           #:*overview-css*
           #:*overview-script*
           #:*readings-script*
           #:*timeline-css*
           #:*weekday-toggle-script*))

(in-package #:septennial/visualization/static)

(defun asset (name)
  "The text of the file NAME in src/visualization/assets/."
  (uiop:read-file-string
   (asdf:system-relative-pathname "septennial"
                                  (concatenate 'string "src/visualization/assets/" name))
   :external-format :utf-8))

(defparameter *timeline-css* (asset "timeline.css")
  "The timelines' and calendar's stylesheet; the overviews add their own to it.")

(defparameter *overview-css* (asset "overview.css"))

(defparameter *calendar-overview-css* (asset "calendar-overview.css"))

(defparameter *chart-css* (asset "chart.css"))

(defparameter *readings-script* (asset "readings.js")
  "Opens the readings dialog for a seder or festival card.")

(defparameter *links-script* (asset "links.js")
  "Draws the curves joining each seder's two readings in the :ROUNDS layout.
Positions come from the laid-out page, so they are computed in the browser
and redrawn when the window is resized.")

(defparameter *weekday-toggle-script* (asset "weekday-toggle.js")
  "Hides the weekday festivals when the checkbox in the header is cleared.")

(defparameter *overview-script* (asset "overview.js")
  "Draws the overview from its JSON, and handles zoom, cycle choice and hover.")

(defparameter *calendar-overview-script* (asset "calendar-overview.js")
  "Draws the calendar overview from its JSON, and handles zoom, grouping,
cycle choice, hover and clicks.")
