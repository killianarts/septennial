;;; An optional desktop window for looking up the septennial cycle's
;;; readings.  It is its own system in this repository, apart from the
;;; portable calendar and shemittah systems, because almighty-bolt runs on
;;; SBCL 2.6+ (macOS, Windows 11, and Linux under Wayland).
;;;
;;;   sbcl --load scripts/readings-app.lisp

(defsystem "septennial-app"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description
  "A window that shows the readings of the next Shabbat or festival, finds
the readings for any Hebrew or Gregorian date, converts between the two,
shows a month at a time, and gives candle lighting and havdalah for a
chosen city."
  :depends-on ("calendar" "septennial" "septennial/visualization"
               "almighty-bolt" "almighty-bolt-almighty" "almighty-toki")
  :pathname "src/app/"
  :serial t
  :components ((:file "dates")
               (:file "days")
               (:file "places")
               (:file "times")
               (:file "calendar")
               (:file "location")
               (:file "readings")))
