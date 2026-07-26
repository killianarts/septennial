(defsystem "cl-hebcal"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license ""
  :depends-on ("almighty-toki")
  :components ((:module "src"
                :components
                ((:file "cl-hebcal"))
                ;; ((:file "package")
                ;;  (:file "cl-hebcal" :depends-on ("package")))
                ))
  :description "")

(defsystem "cl-hebcal/tests"
  :version "0.1.0"
  :author "Micah Jonah Killian"
  :license ""
  :depends-on ("cl-hebcal" "local-time" "fiasco" "fiveam")
  :components ((:module "tests"
                :components
                ((:file "test-package")
                 (:file "tests" :depends-on ("test-package")))))
  :description ""
  :in-order-to ((test-op (test-op "cl-hebcal-tests"))))
