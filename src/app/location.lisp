;;;; location.lisp --- Choosing where the candles are lit.
;;;;
;;;; A dialog with a field that finds a city by any part of its name, a menu
;;;; of the countries (letters typed in it go to the country they begin), and
;;;; a list of the chosen country's cities, which opens on the chosen one.

(uiop:define-package #:septennial-app/location
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
  (:import-from #:septennial-app/places
                #:countries
                #:country-places
                #:place-city
                #:place-country
                #:place-details
                #:place-label
                #:search-places)
  (:export #:picker
           #:make-picker
           #:location-dialog))

(in-package #:septennial-app/location)


(defstruct (picker (:constructor %make-picker))
  "What the dialog holds while it is open: the place it would choose, and
what is typed in its search field."
  place
  (text ""))

(defun make-picker (place)
  "A picker starting at PLACE."
  (%make-picker :place place))

(defun location-dialog (picker open)
  "Describe the dialog while OPEN, worked through PICKER.  Returns the place
chosen, on the frame it is chosen, and true on the frame the dialog closes
(chosen, cancelled or dismissed)."
  (let ((chosen nil) (closed nil))
    (when (bolt:dialog (:id :location-dialog :open open :title "Where are the candles lit?")
            (let* ((place (picker-place picker))
                   (countries (countries))
                   (cities (country-places (place-country place)))
                   (found (search-places (picker-text picker))))
              (bolt:column (:gap 12)
                (bolt:label "Find a city" :id :find-label :size 13 :color :dim-text)
                (multiple-value-bind (text changed taken)
                    (bolt:combo-box (picker-text picker) (mapcar #'place-label found)
                                    :id :find-city :labelled-by :find-label :width 452
                                    :placeholder "Type a city or country…")
                  (when changed (setf (picker-text picker) text))
                  (when taken
                    (let ((place (find text found :key #'place-label :test #'string=)))
                      (when place
                        (setf (picker-place picker) place
                              (picker-text picker) "")))))
                (bolt:row (:id :country-row :gap 12 :cross-align :center)
                  (bolt:label "Country" :id :country-label :size 13 :color :dim-text)
                  (multiple-value-bind (index changed)
                      (bolt:dropdown countries (position (place-country place) countries :test #'string=)
                                     :id :countries :labelled-by :country-label :width 260)
                    (when changed
                      (setf (picker-place picker)
                            (first (country-places (nth index countries)))))))
                (bolt:column (:id :city-column :gap 4)
                  (bolt:label "City" :id :city-label :size 13 :color :dim-text)
                  (multiple-value-bind (index changed)
                      (bolt:list-box (mapcar #'place-city cities) (position place cities)
                                     :id :cities :labelled-by :city-label
                                     :rows 10 :width 452)
                    (when changed
                      (setf (picker-place picker) (nth index cities)))))
                (bolt:label (place-label (picker-place picker)) :id :chosen-place :size 16)
                (bolt:paragraph (place-details (picker-place picker)) :id :place-details
                                :size 12 :color :dim-text)
                (bolt:row (:id :buttons :gap 8)
                  (when (bolt:button "Cancel" :id :cancel-location :style :secondary)
                    (setf closed t))
                  (when (bolt:button "Use this place" :id :use-location)
                    (setf chosen (picker-place picker) closed t))))))
      ;; Escape.
      (setf closed t))
    (values chosen closed)))
