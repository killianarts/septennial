(defsystem "rgb-mixer"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description "Practice app: mix red, green, and blue with sliders in a native macOS window."
  :depends-on ("cffi" "cl-nextstep")
  :pathname "src/"
  :serial t
  :components ((:file "color")
               (:file "app")))
