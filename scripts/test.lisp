;;;; test.lisp --- Run every test suite, exiting non-zero on a failure.
;;;;
;;;;   sbcl --non-interactive --load scripts/test.lisp

(require :asdf)
(load (merge-pathnames "scripts/registry.lisp" (uiop:getcwd)))

(asdf:load-system "calendar/tests")
(asdf:load-system "septennial/tests")

(uiop:quit
 (if (every (lambda (suite) (uiop:symbol-call :fiveam :run! suite))
            '(:calendar/package :calendar/solar :calendar/rest-days :calendar/limits
              :septennial/package :septennial/readings :septennial/shabbat
              :septennial/chart :septennial/visualization :septennial/limits))
     0
     1))
