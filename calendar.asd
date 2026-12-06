(defsystem "calendar"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain (calendars); GPL-3.0-or-later (solar.lisp)"
  :description
  "Conversion among the Gregorian, ISO, Julian, Islamic, Hebrew, Mayan,
French Revolutionary and Old Hindu calendars, pivoting on absolute (R.D.)
day numbers.  After Dershowitz and Reingold.  Also sunrise, sunset, the
festivals, and candle lighting and havdalah."
  :depends-on ("almighty-toki")
  :pathname "src/calendar/"
  :serial t
  :components ((:file "utils")
               (:file "gregorian")
               (:file "iso")
               (:file "julian")
               (:file "islamic")
               (:file "hebrew")
               (:file "mayan")
               (:file "french")
               (:file "old-hindu")
               (:file "holidays")
               (:file "solar")
               (:file "rest-days")
               ;; Last: it re-exports the packages above.
               (:file "package"))
  :in-order-to ((test-op (test-op "calendar/tests"))))

(defsystem "calendar/tests"
  :depends-on ("calendar" "fiveam")
  :pathname "tests/calendar/"
  :serial t
  :components ((:file "package")
               (:file "solar")
               (:file "rest-days")
               (:file "limits"))
  :perform (test-op (op c)
             (progn
               (symbol-call :fiveam :run! :calendar/package)
               (symbol-call :fiveam :run! :calendar/solar)
               (symbol-call :fiveam :run! :calendar/rest-days)
               (symbol-call :fiveam :run! :calendar/limits))))
