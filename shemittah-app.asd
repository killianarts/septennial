;;; A window for looking up the septennial cycle's readings.  It is its own
;;; system, not part of shemittah.asd, because almighty-bolt runs on SBCL
;;; and macOS only; the rest of the project does not.
;;;
;;;   sbcl --load scripts/readings-app.lisp

(defsystem "shemittah-app"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description
  "A window that shows the readings of the next Shabbat or festival, finds
the readings for any Hebrew or Gregorian date, converts between the two,
shows a month at a time, and gives candle lighting and havdalah for a
chosen city."
  :depends-on ("calendar" "shemittah" "shemittah/visualization" "almighty-bolt" "local-time")
  :pathname "src/app/"
  :serial t
  :components ((:file "dates")
               (:file "days")
               (:file "places")
               (:file "times")
               (:file "calendar")
               (:file "location")
               (:file "readings")))
