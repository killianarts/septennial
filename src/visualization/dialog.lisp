;;;; dialog.lisp --- The dialog every card opens, with the readings it draws on.
;;;;
;;;; For a seder, every column of the chart; for a festival, the author's
;;;; lectionary entry -- Torah, aliyot, maftir and haftarah.  The page
;;;; carries the readings as JSON, and the script builds the dialog's body
;;;; from them when a card is opened.

(uiop:define-package #:shemittah/visualization/dialog
  (:use #:cl)
  (:import-from #:almighty-html
                #:</>)
  (:import-from #:shemittah/readings
                #:shemittah-seder)
  (:import-from #:shemittah/festivals
                #:festival-lectionary
                #:weekday-festival-lectionary)
  (:import-from #:shemittah/visualization/static
                #:*readings-script*)
  (:import-from #:shemittah/visualization/entries
                #:entry-kind
                #:timeline-entry-festivals)
  (:import-from #:shemittah/visualization/labels
                #:json-array
                #:json-string)
  (:import-from #:shemittah/visualization/page
                #:inline-script
                #:json-data)
  (:export #:readings-dialog))

(in-package #:shemittah/visualization/dialog)

(defparameter *reading-fields*
  '((:verses "Torah")
    (:psalms "Psalms")
    (:prophets "Prophets")
    (:peshat "Peshat: Mishnah of Mark, 1–2 Peter &amp; Jude")
    (:luke "Tosefta of Luke")
    (:remes "Remes: Gemara of Acts, Romans &amp; James")
    (:matthew "Matthew")
    (:john "John"))
  "The readings the dialog lists for a seder, as the chart's columns name
them: the seder table key and its label.  Labels are HTML.")

(defun readings-json ()
  "Every seder's readings, as JSON keyed by seder number."
  (with-output-to-string (out)
    (format out "{")
    (loop for n from 1 to 175
          for seder = (shemittah-seder n)
          do (format out "~:[,~;~]~%~s:{~{~a~^,~}}" (= n 1) (princ-to-string n)
                     (loop for key in (list* :title :summary (mapcar #'first *reading-fields*))
                           collect (format nil "~a:~a"
                                           (json-string (string-downcase key))
                                           (json-string (or (getf seder key) ""))))))
    (format out "}")))

(defun reading-fields-json ()
  (format nil "[~{~a~^,~}]"
          (loop for (key label) in *reading-fields*
                collect (format nil "[~a,~a]" (json-string (string-downcase key)) (json-string label)))))

(defun festivals-json (entries &optional (lectionary #'festival-lectionary))
  "The lectionary entries for every festival among ENTRIES, as JSON keyed
by festival name.  LECTIONARY gives a festival's entries from its name."
  (let ((names (remove-duplicates
                (loop for entry in entries
                      append (mapcar #'car (timeline-entry-festivals entry)))
                :test #'string= :from-end t)))
    (format nil "{~{~a~^,~%~}}"
            (loop for name in names
                  collect (format nil "~a:[~{~a~^,~}]" (json-string name)
                                  (loop for e in (funcall lectionary name)
                                        collect (format nil "{\"occasion\":~a,\"torah\":~a,\"aliyot\":~a,\"maftir\":~a,\"psalms\":~a,\"haftarah\":~a}"
                                                        (json-string (getf e :occasion))
                                                        (json-string (getf e :torah))
                                                        (json-array (getf e :aliyot))
                                                        (json-string (getf e :maftir))
                                                        (json-string (getf e :psalms))
                                                        (json-array (getf e :haftarah)))))))))

(defun readings-dialog (entries)
  "The dialog, the readings of every seder and of the festivals among
ENTRIES, and the script that opens it."
  (</> (<>
         (dialog :id "readings" :aria-labelledby "readings-title"
           (header
             (div (h2 :id "readings-title") (p))
             (button :class "close" :type "button" :aria-label "Close" "×"))
           (div :class "body"))
         (json-data "seder-readings" (readings-json))
         (json-data "reading-fields" (reading-fields-json))
         (json-data "festival-readings"
                    (festivals-json (remove :weekday entries :key #'entry-kind)))
         (json-data "weekday-readings"
                    (festivals-json (remove :weekday entries :key #'entry-kind :test-not #'eq)
                                    #'weekday-festival-lectionary))
         (inline-script *readings-script*))))
