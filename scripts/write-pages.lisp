;;;; write-pages.lisp --- Write the pages under doc/septennial/.
;;;;
;;;;   sbcl --non-interactive --load scripts/write-pages.lisp
;;;;
;;;; The timelines, calendars and overviews of every cycle in
;;;; *OVERVIEW-CYCLES* go to doc/septennial/timelines/, and the charts of the
;;;; author's cycle and the next to doc/septennial/charts/.

(require :asdf)
(load (merge-pathnames "scripts/registry.lisp" (uiop:getcwd)))

(asdf:load-system "septennial/visualization")

(septennial/visualization:write-timelines #p"doc/septennial/timelines/")

(ensure-directories-exist #p"doc/septennial/charts/")
(dolist (year '(5783 5790))
  (septennial/visualization:write-chart-html
   (septennial:shemittah-chart year)
   (format nil "doc/septennial/charts/cycle-~d.html" year)))
