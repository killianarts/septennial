(defsystem "septennial"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description
  "The Bet Din Bet El septennial Torah cycle: the 175 sedarim, the author's
dated chart, the festival lectionary, the chart laid onto any cycle, and
each Shabbat's candles, readings and havdalah."
  :depends-on ("calendar" "almighty-toki")
  :pathname "src/septennial/"
  :serial t
  :components ((:file "readings-data")
               (:file "readings")
               (:file "lectionary-data")
               (:file "festivals")
               (:file "chart")
               (:file "shabbat")
               ;; Last: it re-exports the packages above.
               (:file "package"))
  :in-order-to ((test-op (test-op "septennial/tests"))))

(defsystem "septennial/visualization"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description
  "HTML pages of the septennial cycle: the chart, the timelines, the
calendar, and overviews comparing any number of cycles."
  :depends-on ("septennial" "almighty-html")
  :pathname "src/visualization/"
  :serial t
  :components ((:module "assets"
                :components ((:static-file "timeline.css")
                             (:static-file "overview.css")
                             (:static-file "calendar-overview.css")
                             (:static-file "chart.css")
                             (:static-file "readings.js")
                             (:static-file "links.js")
                             (:static-file "weekday-toggle.js")
                             (:static-file "overview.js")
                             (:static-file "calendar-overview.js")))
               (:file "static")
               (:file "entries")
               (:file "labels")
               (:file "page")
               (:file "dialog")
               (:file "chart")
               (:file "timeline")
               (:file "calendar")
               (:file "overview")
               (:file "calendar-overview")
               (:file "pages")
               ;; Last: it re-exports from the files above.
               (:file "package")))

(defsystem "septennial/tests"
  :depends-on ("septennial" "septennial/visualization" "fiveam")
  :pathname "tests/septennial/"
  :serial t
  :components ((:file "package")
               (:file "readings")
               (:file "shabbat")
               (:file "chart")
               (:file "visualization")
               (:file "limits"))
  :perform (test-op (op c)
             (progn
               (symbol-call :fiveam :run! :septennial/package)
               (symbol-call :fiveam :run! :septennial/readings)
               (symbol-call :fiveam :run! :septennial/shabbat)
               (symbol-call :fiveam :run! :septennial/chart)
               (symbol-call :fiveam :run! :septennial/visualization)
               (symbol-call :fiveam :run! :septennial/limits))))
