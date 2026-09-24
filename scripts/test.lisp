;;;; test.lisp --- Run every test suite, exiting non-zero on a failure.
;;;;
;;;;   sbcl --non-interactive --load scripts/test.lisp

(require :asdf)
(load (merge-pathnames "scripts/registry.lisp" (uiop:getcwd)))

(asdf:load-system "calendar/tests")
(asdf:load-system "shemittah/tests")

(uiop:quit
 (if (every (lambda (suite) (uiop:symbol-call :fiveam :run! suite))
            '(:calendar/package :calendar/solar :calendar/rest-days :calendar/limits
              :shemittah/package :shemittah/readings :shemittah/shabbat
              :shemittah/chart :shemittah/visualization :shemittah/limits))
     0
     1))
