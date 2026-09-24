(defsystem "window"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license "Public domain"
  :description "Practice app: open a native macOS window from Common Lisp."
  :depends-on ("cffi" "cl-nextstep")
  :pathname "src/"
  :serial t
  :components ((:file "app")))
