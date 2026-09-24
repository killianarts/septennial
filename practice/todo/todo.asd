(defsystem "todo"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description "Practice app: a to-do list in a native macOS table view."
  :depends-on ("cffi" "cl-nextstep")
  :pathname "src/"
  :serial t
  :components ((:file "items")
               (:file "app")))
