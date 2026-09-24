;;;; write-pages.lisp --- Write the pages under doc/shemittah/.
;;;;
;;;;   sbcl --non-interactive --load scripts/write-pages.lisp
;;;;
;;;; The timelines, calendars and overviews of every cycle in
;;;; *OVERVIEW-CYCLES* go to doc/shemittah/timelines/, and the charts of the
;;;; author's cycle and the next to doc/shemittah/charts/.

(require :asdf)
(load (merge-pathnames "scripts/registry.lisp" (uiop:getcwd)))

(asdf:load-system "shemittah/visualization")

(shemittah/visualization:write-timelines #p"doc/shemittah/timelines/")

(ensure-directories-exist #p"doc/shemittah/charts/")
(dolist (year '(5783 5790))
  (shemittah/visualization:write-chart-html
   (shemittah:shemittah-chart year)
   (format nil "doc/shemittah/charts/cycle-~d.html" year)))
