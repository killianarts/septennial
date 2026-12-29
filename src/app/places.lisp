;;;; places.lisp --- Where the candles are lit: cities to choose from.
;;;;
;;;; A short gazetteer of cities with Jewish communities and the world's
;;;; large cities, grouped by country, each with its latitude, longitude
;;;; and IANA time zone.  A few Israeli cities light earlier than the usual
;;;; eighteen minutes before sunset, as their custom is.  The choice is
;;;; kept in ~/.config/septennial-app/location.sexp; until there is one, the
;;;; first city in this computer's time zone is used.

(uiop:define-package #:septennial-app/places
  (:use #:cl)
  (:import-from #:calendar/solar
                #:make-location)
  (:export #:place
           #:place-country
           #:place-city
           #:place-latitude
           #:place-longitude
           #:place-timezone
           #:place-minutes
           #:place-israel-p
           #:place-location
           #:place-label
           #:place-details
           #:countries
           #:country-places
           #:find-place
           #:search-places
           #:default-place
           #:save-place))

(in-package #:septennial-app/places)

(defparameter *gazetteer*
  '(("Argentina"
     ("Buenos Aires" -34.60 -58.38 "America/Argentina/Buenos_Aires")
     ("Córdoba" -31.42 -64.18 "America/Argentina/Cordoba")
     ("Rosario" -32.95 -60.64 "America/Argentina/Cordoba"))
    ("Australia"
     ("Adelaide" -34.93 138.60 "Australia/Adelaide")
     ("Brisbane" -27.47 153.03 "Australia/Brisbane")
     ("Gold Coast" -28.02 153.40 "Australia/Brisbane")
     ("Melbourne" -37.81 144.96 "Australia/Melbourne")
     ("Perth" -31.95 115.86 "Australia/Perth")
     ("Sydney" -33.87 151.21 "Australia/Sydney"))
    ("Austria"
     ("Vienna" 48.21 16.37 "Europe/Vienna"))
    ("Belgium"
     ("Antwerp" 51.22 4.40 "Europe/Brussels")
     ("Brussels" 50.85 4.35 "Europe/Brussels"))
    ("Brazil"
     ("Belo Horizonte" -19.92 -43.94 "America/Sao_Paulo")
     ("Porto Alegre" -30.03 -51.23 "America/Sao_Paulo")
     ("Recife" -8.05 -34.88 "America/Recife")
     ("Rio de Janeiro" -22.91 -43.17 "America/Sao_Paulo")
     ("São Paulo" -23.55 -46.63 "America/Sao_Paulo"))
    ("Canada"
     ("Calgary" 51.05 -114.07 "America/Edmonton")
     ("Halifax" 44.65 -63.57 "America/Halifax")
     ("Montreal" 45.50 -73.57 "America/Toronto")
     ("Ottawa" 45.42 -75.70 "America/Toronto")
     ("Toronto" 43.65 -79.38 "America/Toronto")
     ("Vancouver" 49.28 -123.12 "America/Vancouver")
     ("Winnipeg" 49.90 -97.14 "America/Winnipeg"))
    ("Chile"
     ("Santiago" -33.45 -70.67 "America/Santiago"))
    ("China"
     ("Beijing" 39.90 116.41 "Asia/Shanghai")
     ("Hong Kong" 22.32 114.17 "Asia/Hong_Kong")
     ("Shanghai" 31.23 121.47 "Asia/Shanghai"))
    ("Colombia"
     ("Bogotá" 4.71 -74.07 "America/Bogota")
     ("Medellín" 6.24 -75.58 "America/Bogota"))
    ("Costa Rica"
     ("San José" 9.93 -84.09 "America/Costa_Rica"))
    ("Czechia"
     ("Prague" 50.08 14.44 "Europe/Prague"))
    ("Denmark"
     ("Copenhagen" 55.68 12.57 "Europe/Copenhagen"))
    ("Egypt"
     ("Cairo" 30.04 31.24 "Africa/Cairo"))
    ("Ethiopia"
     ("Addis Ababa" 9.03 38.74 "Africa/Addis_Ababa"))
    ("Finland"
     ("Helsinki" 60.17 24.94 "Europe/Helsinki"))
    ("France"
     ("Lyon" 45.76 4.84 "Europe/Paris")
     ("Marseille" 43.30 5.37 "Europe/Paris")
     ("Nice" 43.70 7.27 "Europe/Paris")
     ("Paris" 48.86 2.35 "Europe/Paris")
     ("Strasbourg" 48.57 7.75 "Europe/Paris")
     ("Toulouse" 43.60 1.44 "Europe/Paris"))
    ("Georgia"
     ("Tbilisi" 41.72 44.79 "Asia/Tbilisi"))
    ("Germany"
     ("Berlin" 52.52 13.40 "Europe/Berlin")
     ("Cologne" 50.94 6.96 "Europe/Berlin")
     ("Düsseldorf" 51.23 6.77 "Europe/Berlin")
     ("Frankfurt" 50.11 8.68 "Europe/Berlin")
     ("Hamburg" 53.55 9.99 "Europe/Berlin")
     ("Munich" 48.14 11.58 "Europe/Berlin"))
    ("Greece"
     ("Athens" 37.98 23.73 "Europe/Athens")
     ("Thessaloniki" 40.64 22.94 "Europe/Athens"))
    ("Hungary"
     ("Budapest" 47.50 19.04 "Europe/Budapest"))
    ("India"
     ("Delhi" 28.61 77.21 "Asia/Kolkata")
     ("Kochi" 9.93 76.27 "Asia/Kolkata")
     ("Mumbai" 19.08 72.88 "Asia/Kolkata"))
    ("Ireland"
     ("Dublin" 53.35 -6.26 "Europe/Dublin"))
    ("Israel"
     ("Ashdod" 31.80 34.65 "Asia/Jerusalem")
     ("Be'er Sheva" 31.25 34.79 "Asia/Jerusalem")
     ("Beit Shemesh" 31.75 34.99 "Asia/Jerusalem")
     ("Bnei Brak" 32.08 34.83 "Asia/Jerusalem")
     ("Eilat" 29.56 34.95 "Asia/Jerusalem")
     ("Haifa" 32.79 34.99 "Asia/Jerusalem" 30)
     ("Jerusalem" 31.78 35.22 "Asia/Jerusalem" 40)
     ("Modi'in" 31.90 35.01 "Asia/Jerusalem")
     ("Netanya" 32.33 34.86 "Asia/Jerusalem")
     ("Petah Tikva" 32.09 34.89 "Asia/Jerusalem" 40)
     ("Rishon LeZion" 31.97 34.80 "Asia/Jerusalem")
     ("Safed" 32.96 35.50 "Asia/Jerusalem")
     ("Tel Aviv" 32.09 34.78 "Asia/Jerusalem")
     ("Tiberias" 32.79 35.53 "Asia/Jerusalem")
     ("Zikhron Ya'akov" 32.57 34.95 "Asia/Jerusalem" 30))
    ("Italy"
     ("Florence" 43.77 11.26 "Europe/Rome")
     ("Milan" 45.46 9.19 "Europe/Rome")
     ("Rome" 41.90 12.50 "Europe/Rome")
     ("Venice" 45.44 12.32 "Europe/Rome"))
    ("Japan"
     ("Fukuoka" 33.59 130.40 "Asia/Tokyo")
     ("Hiroshima" 34.39 132.46 "Asia/Tokyo")
     ("Kobe" 34.69 135.20 "Asia/Tokyo")
     ("Kyoto" 35.01 135.77 "Asia/Tokyo")
     ("Nagoya" 35.18 136.91 "Asia/Tokyo")
     ("Naha" 26.21 127.68 "Asia/Tokyo")
     ("Osaka" 34.69 135.50 "Asia/Tokyo")
     ("Sapporo" 43.06 141.35 "Asia/Tokyo")
     ("Sendai" 38.27 140.87 "Asia/Tokyo")
     ("Tokyo" 35.68 139.69 "Asia/Tokyo")
     ("Yokohama" 35.44 139.64 "Asia/Tokyo"))
    ("Kenya"
     ("Nairobi" -1.29 36.82 "Africa/Nairobi"))
    ("Mexico"
     ("Cancún" 21.16 -86.85 "America/Cancun")
     ("Guadalajara" 20.66 -103.35 "America/Mexico_City")
     ("Mexico City" 19.43 -99.13 "America/Mexico_City")
     ("Monterrey" 25.69 -100.32 "America/Monterrey"))
    ("Morocco"
     ("Casablanca" 33.57 -7.59 "Africa/Casablanca")
     ("Marrakesh" 31.63 -8.01 "Africa/Casablanca"))
    ("Netherlands"
     ("Amsterdam" 52.37 4.90 "Europe/Amsterdam")
     ("Rotterdam" 51.92 4.48 "Europe/Amsterdam")
     ("The Hague" 52.08 4.30 "Europe/Amsterdam"))
    ("New Zealand"
     ("Auckland" -36.85 174.76 "Pacific/Auckland")
     ("Wellington" -41.29 174.78 "Pacific/Auckland"))
    ("Nigeria"
     ("Lagos" 6.52 3.38 "Africa/Lagos"))
    ("Norway"
     ("Oslo" 59.91 10.75 "Europe/Oslo"))
    ("Panama"
     ("Panama City" 8.98 -79.52 "America/Panama"))
    ("Peru"
     ("Lima" -12.05 -77.04 "America/Lima"))
    ("Philippines"
     ("Manila" 14.60 120.98 "Asia/Manila"))
    ("Poland"
     ("Kraków" 50.06 19.94 "Europe/Warsaw")
     ("Warsaw" 52.23 21.01 "Europe/Warsaw"))
    ("Portugal"
     ("Lisbon" 38.72 -9.14 "Europe/Lisbon")
     ("Porto" 41.16 -8.63 "Europe/Lisbon"))
    ("Romania"
     ("Bucharest" 44.43 26.10 "Europe/Bucharest"))
    ("Russia"
     ("Moscow" 55.76 37.62 "Europe/Moscow")
     ("Saint Petersburg" 59.93 30.34 "Europe/Moscow"))
    ("Singapore"
     ("Singapore" 1.35 103.82 "Asia/Singapore"))
    ("South Africa"
     ("Cape Town" -33.92 18.42 "Africa/Johannesburg")
     ("Durban" -29.86 31.02 "Africa/Johannesburg")
     ("Johannesburg" -26.20 28.05 "Africa/Johannesburg"))
    ("South Korea"
     ("Busan" 35.18 129.08 "Asia/Seoul")
     ("Seoul" 37.57 126.98 "Asia/Seoul"))
    ("Spain"
     ("Barcelona" 41.39 2.17 "Europe/Madrid")
     ("Madrid" 40.42 -3.70 "Europe/Madrid")
     ("Málaga" 36.72 -4.42 "Europe/Madrid"))
    ("Sweden"
     ("Gothenburg" 57.71 11.97 "Europe/Stockholm")
     ("Stockholm" 59.33 18.07 "Europe/Stockholm"))
    ("Switzerland"
     ("Basel" 47.56 7.59 "Europe/Zurich")
     ("Geneva" 46.20 6.14 "Europe/Zurich")
     ("Zurich" 47.38 8.54 "Europe/Zurich"))
    ("Thailand"
     ("Bangkok" 13.76 100.50 "Asia/Bangkok"))
    ("Turkey"
     ("Istanbul" 41.01 28.98 "Europe/Istanbul"))
    ("Ukraine"
     ("Dnipro" 48.46 35.05 "Europe/Kyiv")
     ("Kyiv" 50.45 30.52 "Europe/Kyiv")
     ("Odesa" 46.48 30.72 "Europe/Kyiv"))
    ("United Arab Emirates"
     ("Abu Dhabi" 24.45 54.38 "Asia/Dubai")
     ("Dubai" 25.20 55.27 "Asia/Dubai"))
    ("United Kingdom"
     ("Birmingham" 52.49 -1.89 "Europe/London")
     ("Gateshead" 54.96 -1.60 "Europe/London")
     ("Glasgow" 55.86 -4.25 "Europe/London")
     ("Leeds" 53.80 -1.55 "Europe/London")
     ("London" 51.51 -0.13 "Europe/London")
     ("Manchester" 53.48 -2.24 "Europe/London"))
    ("United States"
     ("Anchorage" 61.22 -149.90 "America/Anchorage")
     ("Atlanta" 33.75 -84.39 "America/New_York")
     ("Baltimore" 39.29 -76.61 "America/New_York")
     ("Boca Raton" 26.37 -80.13 "America/New_York")
     ("Boston" 42.36 -71.06 "America/New_York")
     ("Brooklyn" 40.68 -73.94 "America/New_York")
     ("Chicago" 41.88 -87.63 "America/Chicago")
     ("Cleveland" 41.50 -81.69 "America/New_York")
     ("Dallas" 32.78 -96.80 "America/Chicago")
     ("Denver" 39.74 -104.99 "America/Denver")
     ("Detroit" 42.33 -83.05 "America/Detroit")
     ("Honolulu" 21.31 -157.86 "Pacific/Honolulu")
     ("Houston" 29.76 -95.37 "America/Chicago")
     ("Lakewood" 40.10 -74.22 "America/New_York")
     ("Las Vegas" 36.17 -115.14 "America/Los_Angeles")
     ("Los Angeles" 34.05 -118.24 "America/Los_Angeles")
     ("Miami" 25.76 -80.19 "America/New_York")
     ("Minneapolis" 44.98 -93.27 "America/Chicago")
     ("New York" 40.71 -74.01 "America/New_York")
     ("Philadelphia" 39.95 -75.17 "America/New_York")
     ("Phoenix" 33.45 -112.07 "America/Phoenix")
     ("Portland" 45.52 -122.68 "America/Los_Angeles")
     ("Salt Lake City" 40.76 -111.89 "America/Denver")
     ("San Diego" 32.72 -117.16 "America/Los_Angeles")
     ("San Francisco" 37.77 -122.42 "America/Los_Angeles")
     ("Seattle" 47.61 -122.33 "America/Los_Angeles")
     ("St. Louis" 38.63 -90.20 "America/Chicago")
     ("Washington, D.C." 38.91 -77.04 "America/New_York"))
    ("Uruguay"
     ("Montevideo" -34.90 -56.16 "America/Montevideo"))
    ("Venezuela"
     ("Caracas" 10.48 -66.90 "America/Caracas")))
  "Country, then its cities: name, latitude (north +), longitude (east +),
IANA time zone, and the minutes before sunset candles are lit where the
custom is not eighteen.  Countries and cities in alphabetical order.")

(defstruct (place (:constructor %make-place))
  country city latitude longitude timezone (minutes 18) location)

(defun make-place (country city latitude longitude timezone &optional (minutes 18))
  (%make-place :country country :city city :latitude latitude :longitude longitude
               :timezone timezone :minutes minutes
               :location (make-location :latitude latitude :longitude longitude
                                        :timezone timezone
                                        :name (format nil "~a, ~a" city country))))

(defvar *places*
  (coerce (loop :for (country . cities) :in *gazetteer*
                :append (loop :for (city latitude longitude timezone minutes) :in cities
                              :collect (make-place country city latitude longitude timezone
                                                   (or minutes 18))))
          'vector)
  "Every place of *GAZETTEER*, in its order.")

(defun place-israel-p (place)
  "True in Israel, where a festival is kept one day and not two."
  (string= (place-country place) "Israel"))

(defun place-label (place)
  "\"Tokyo, Japan\"."
  (format nil "~a, ~a" (place-city place) (place-country place)))

(defun place-details (place)
  "\"35.68° N, 139.69° E · Asia/Tokyo · candles 18 minutes before sunset\"."
  (let ((latitude (place-latitude place)) (longitude (place-longitude place)))
    (format nil "~,2f° ~:[S~;N~], ~,2f° ~:[W~;E~] · ~a · candles ~d minutes before sunset"
            (abs latitude) (>= latitude 0) (abs longitude) (>= longitude 0)
            (place-timezone place) (place-minutes place))))

(defun countries ()
  (mapcar #'first *gazetteer*))

(defun country-places (country)
  "The places of COUNTRY, in order."
  (coerce (remove country *places* :key #'place-country :test-not #'string=) 'list))

(defun find-place (country city)
  (find-if (lambda (place) (and (string= country (place-country place))
                                (string= city (place-city place))))
           *places*))

(defun search-places (text &key (limit 10))
  "Places whose \"City, Country\" contains TEXT, those whose city starts with
it first; at most LIMIT."
  (let ((text (string-trim " " text)))
    (when (plusp (length text))
      (let ((starts '()) (contains '()))
        (loop :for place :across *places*
              :do (cond ((eql 0 (search text (place-city place) :test #'char-equal))
                         (push place starts))
                        ((search text (place-label place) :test #'char-equal)
                         (push place contains))))
        (let ((found (append (nreverse starts) (nreverse contains))))
          (subseq found 0 (min limit (length found))))))))

;;; Remembering the choice.

(defun saved-file ()
  (uiop:xdg-config-home "septennial-app/location.sexp"))

(defun save-place (place)
  "Keep PLACE as the one to start with next time."
  (let ((file (saved-file)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (prin1 (list :country (place-country place) :city (place-city place)) out)
        (terpri out)))
    place))

(defun saved-place ()
  (ignore-errors
   (with-open-file (in (saved-file) :if-does-not-exist nil)
     (when in
       (let ((form (with-standard-io-syntax
                     (let ((*read-eval* nil)) (read in nil)))))
         (find-place (getf form :country) (getf form :city)))))))

(defun machine-timezone ()
  "This computer's IANA time zone, from TZ or the /etc/localtime link."
  (or (let ((tz (uiop:getenv "TZ"))) (and tz (plusp (length tz)) (string-left-trim ":" tz)))
      (ignore-errors
       (let* ((path (namestring (truename "/etc/localtime")))
              (at (search "zoneinfo/" path)))
         (and at (subseq path (+ at (length "zoneinfo/"))))))))

(defun default-place ()
  "The place chosen last time; else a city in this computer's time zone;
else Jerusalem."
  (or (saved-place)
      (let ((tz (machine-timezone)))
        (and tz
             ;; The zone's namesake city if there is one, Tokyo for Asia/Tokyo.
             (or (find-if (lambda (place)
                            (and (string= tz (place-timezone place))
                                 (search (place-city place) (substitute #\Space #\_ tz))))
                          *places*)
                 (find tz *places* :key #'place-timezone :test #'string=))))
      (find-place "Israel" "Jerusalem")))
