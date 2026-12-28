(defsystem "almighty-toki"
  :version "1.1.0"
  :description "Convenient and Powerful Datetime Operations built on local-time"
  :author "Micah Killian"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :license "MIT"
  :pathname "src"
  :serial t
  :depends-on ("uiop")
  :components ((:file "local-time")
               (:file "creation")
               (:file "timezone")
               (:file "arithmetic")
               (:file "duration")
               (:file "predicates")
               (:file "boundaries")
               (:file "iteration")
               (:file "format")
               (:file "properties")
               (:file "diff-human")
               (:file "testing")
               (:file "calendar")
               (:file "package"))
  :in-order-to ((test-op (test-op "almighty-toki/tests"))))

(defsystem "almighty-toki/tests"
  :depends-on (:almighty-toki :lisp-unit2 :fiasco :alexandria)
  :components ((:module "t"
                :serial t
                :components
                ((:module "local-time"
                  :serial t
                  :components ((:file "package")
                               (:file "simple")
                               (:file "comparison")
                               (:file "formatting")
                               (:file "parsing")
                               (:file "timezone")))
                 (:file "creation")
                 (:file "timezone")
                 (:file "arithmetic")
                 (:file "duration")
                 (:file "iteration")
                 (:file "predicates")
                 (:file "boundaries")
                 (:file "format")
                 (:file "properties")
                 (:file "diff-human")
                 (:file "testing")
                 (:file "calendar")
                 (:file "timezone-consistency"))))
  :perform (test-op (o s)
                    (let ((failures nil))
                      (unless (uiop:symbol-call :fiasco :run-package-tests
                                                :package :almighty-toki/t/local-time)
                        (push :almighty-toki/t/local-time failures))
                      (dolist (pkg '(:almighty-toki/t/creation
                                     :almighty-toki/t/timezone
                                     :almighty-toki/t/arithmetic
                                     :almighty-toki/t/duration
                                     :almighty-toki/t/iteration
                                     :almighty-toki/t/predicates
                                     :almighty-toki/t/boundaries
                                     :almighty-toki/t/format
                                     :almighty-toki/t/properties
                                     :almighty-toki/t/diff-human
                                     :almighty-toki/t/testing
                                     :almighty-toki/t/calendar
                                     :almighty-toki/t/timezone-consistency))
                        (let ((db (uiop:symbol-call :lisp-unit2 :run-tests
                                                    :package pkg)))
                          (format t "~&~A: ~A~%" pkg db)
                          (when (or (uiop:symbol-call :lisp-unit2 :failed db)
                                    (uiop:symbol-call :lisp-unit2 :errors db))
                            (uiop:symbol-call :lisp-unit2 :print-failure-summary db)
                            (push pkg failures))))
                      (when failures
                        (error "Tests failed in: ~{~S~^, ~}" (nreverse failures))))))
