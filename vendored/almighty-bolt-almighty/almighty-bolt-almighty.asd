(defsystem "almighty-bolt-almighty"
  :version "0.1.0"
  :description "The Almighty design system for almighty-bolt: square, glossy faces lit from above, in white, blue and gray"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("almighty-bolt")
  :components ((:file "drawing")
               (:file "style")
               (:file "themes")
               (:file "almighty-bolt-almighty"))
  :in-order-to ((test-op (test-op "almighty-bolt-almighty/tests"))))

(defsystem "almighty-bolt-almighty/tests"
  :description "Apps drawn in the design system's themes and worked as a person would, with no window"
  :depends-on ("almighty-bolt-almighty" "almighty-bolt/test-support" "lisp-unit2")
  :pathname "t"
  :components ((:file "almighty"))
  :perform (test-op (o s)
                    (let* ((db (uiop:symbol-call :lisp-unit2 :run-tests
                                                 :package :almighty-bolt-almighty/t/almighty))
                           (bad (append (uiop:symbol-call :lisp-unit2 :failed db)
                                        (uiop:symbol-call :lisp-unit2 :errors db))))
                      (uiop:symbol-call :lisp-unit2 :print-summary db)
                      (when bad
                        (error "~d Almighty tests failed." (length bad))))))
