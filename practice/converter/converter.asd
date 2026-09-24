(defsystem "converter"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description "Practice app: convert Fahrenheit and Celsius in a native macOS window."
  :depends-on ("cffi" "cl-nextstep")
  :pathname "src/"
  :serial t
  :components ((:file "temperature")
               (:file "app")))
