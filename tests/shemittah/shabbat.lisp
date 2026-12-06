;;;; shabbat.lisp --- Tests for shemittah/shabbat.
;;;;
;;;; The summary is a join, so most of these check that the pieces line up
;;;; with what the underlying modules say on their own, rather than
;;;; re-deriving sunset or the seder sequence a second time.

(defpackage #:shemittah/shabbat-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:test)
  (:import-from #:calendar
                #:absolute-from-gregorian
                #:absolute-from-hebrew
                #:candle-lighting-at
                #:candle-lighting-for
                #:chol-hamoed
                #:chol-hamoed-p
                #:festival-day
                #:gregorian-from-absolute
                #:havdalah-at
                #:havdalah-for
                #:hebrew-leap-year
                #:hebrew-month-name
                #:location-timezone
                #:make-location
                #:next-rest-day
                #:observance-bounds
                #:rest-day-name
                #:rest-day-p
                #:shabbat-day-p
                #:yom-tov
                #:yom-tov-p)
  (:import-from #:shemittah
                #:format-observance
                #:format-shabbat
                #:observance
                #:observance-day-candles-after-nightfall-p
                #:observance-day-name
                #:observance-day-reading
                #:observance-days
                #:observance-end
                #:observance-havdalah
                #:observance-havdalah-date
                #:observance-start
                #:shabbat
                #:shabbat-absolute
                #:shabbat-candles
                #:shabbat-erev-date
                #:shabbat-gregorian-date
                #:shabbat-havdalah
                #:shabbat-havdalah-date
                #:shabbat-hebrew-date
                #:shabbat-occasion
                #:shabbat-reading
                #:shabbat-readings
                #:torah-reading-kind
                #:torah-reading-seder
                #:torah-reading-verses)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:shemittah/shabbat-tests)

(def-suite :shemittah/shabbat
  :description "Candles, readings and havdalah, joined.")

(in-suite :shemittah/shabbat)

(defparameter *nyc*
  (make-location :latitude 40.7128d0
                 :longitude -74.006d0
                 :timezone "America/New_York"
                 :name "New York"))

(defun local-hm (timestamp)
  (multiple-value-bind (nsec ss mm hh)
      (at:decode-timestamp
       timestamp
       :timezone (calendar/solar::canonicalize-timezone
                  (location-timezone *nyc*)))
    (declare (ignore nsec ss))
    (list hh mm)))

;;; Which day it picks.

(test saturday-yields-itself
  "8 Tishri 5787 is a Saturday, so it is its own Shabbat."
  (let ((s (shabbat '(7 8 5787))))
    (is (= (absolute-from-hebrew '(7 8 5787)) (shabbat-absolute s)))
    (is (equal '(7 8 5787) (shabbat-hebrew-date s)))))

(test weekday-yields-the-coming-shabbat
  "A Wednesday resolves forward, not back."
  (let ((wednesday (shabbat '(7 5 5787)))
        (saturday (shabbat '(7 8 5787))))
    (is (= (shabbat-absolute saturday) (shabbat-absolute wednesday)))))

(test erev-is-the-friday-before
  (let ((s (shabbat '(7 8 5787))))
    (is (= (1- (shabbat-absolute s))
           (absolute-from-gregorian (shabbat-erev-date s))))))

(test gregorian-and-hebrew-input-agree
  (is (= (shabbat-absolute (shabbat '(7 6 5783)))
         (shabbat-absolute (shabbat '(10 1 2022))))))

;;; The join.

(test candles-are-erev-candle-lighting
  "SHABBAT-CANDLES is CANDLE-LIGHTING-AT on the Friday."
  (let ((s (shabbat '(7 8 5787) :location *nyc*)))
    (is (at:timestamp= (shabbat-candles s)
                       (candle-lighting-at (shabbat-erev-date s) *nyc*)))))

(test havdalah-is-saturday-nightfall
  "On an ordinary Shabbat -- a run of one rest day -- SHABBAT-HAVDALAH is
HAVDALAH-AT on the Saturday itself."
  (let ((s (shabbat '(7 8 5787) :location *nyc*)))
    (is (equal (shabbat-gregorian-date s) (shabbat-havdalah-date s)))
    (is (at:timestamp= (shabbat-havdalah s)
                       (havdalah-at (shabbat-gregorian-date s) *nyc*)))))

(test candles-precede-havdalah
  (let ((s (shabbat '(7 8 5787) :location *nyc*)))
    (is (at:timestamp< (shabbat-candles s) (shabbat-havdalah s)))))

(test reading-matches-the-shemittah-table
  (let ((s (shabbat '(7 6 5783))))
    (is (= 1 (torah-reading-seder (shabbat-reading s))))
    (is (equal "Genesis 2:4 - 3:21" (torah-reading-verses (shabbat-reading s))))
    (is (search "Shabbat Shuvah" (shabbat-occasion s)))))

(test combined-sedarim-are-both-read-and-printed
  "20 Shevat 5783 reads sedarim 19 and 20 together."
  (let ((s (shabbat '(11 20 5783))))
    (is (equal '(19 20) (mapcar #'torah-reading-seder (shabbat-reading s))))
    (let ((text (with-output-to-string (out) (format-shabbat s out))))
      (is (search "Seder 19" text))
      (is (search "Seder 20" text))
      (is (search "Genesis 24:1 - 24:41" text)))))

(test festival-shabbat-has-no-seder
  "11 Adar 5786 is Shabbat Zachor; the seder sequence skips it."
  (let ((s (shabbat '(12 11 5786))))
    (is (eq :festival (torah-reading-kind (shabbat-reading s))))
    (is (null (torah-reading-seder (shabbat-reading s))))
    (is (search "Zachor" (shabbat-occasion s)))))

(test nyc-8-tishri-5787
  "Regression: candles 6:41pm, havdalah 7:39pm EDT."
  (let ((s (shabbat '(7 8 5787) :location *nyc*)))
    (is (equal '(18 41) (local-hm (shabbat-candles s))))
    (is (equal '(19 39) (local-hm (shabbat-havdalah s))))))

(test candle-minutes-and-opinion-are-honoured
  (let ((default (shabbat '(7 8 5787) :location *nyc*))
        (jerusalem-custom (shabbat '(7 8 5787) :location *nyc* :candle-minutes 40))
        (tam (shabbat '(7 8 5787) :location *nyc* :havdalah-opinion :rabbeinu-tam)))
    (is (= 22 (round (at:timestamp-difference (shabbat-candles default)
                                              (shabbat-candles jerusalem-custom))
                     60)))
    (is (at:timestamp< (shabbat-havdalah default) (shabbat-havdalah tam)))))

;;; Degrading gracefully.

(test without-a-location-there-are-no-times
  (let ((s (shabbat '(7 8 5787))))
    (is (null (shabbat-candles s)))
    (is (null (shabbat-havdalah s)))
    (is (not (null (shabbat-reading s))))))

(test outside-the-table-there-is-no-reading
  "The dated table stops at 6 Tishri 5790."
  (let ((s (shabbat '(4 1 2030) :location *nyc*)))
    (is (null (shabbat-reading s)))
    (is (null (shabbat-readings s)))
    (is (not (null (shabbat-candles s))))))


;;; Display.

(test format-shabbat-mentions-the-reading
  (let* ((s (shabbat '(7 6 5783) :location *nyc*))
         (text (with-output-to-string (out) (format-shabbat s out))))
    (is (search "6 Tishri 5783" text))
    (is (search "Genesis 2:4 - 3:21" text))
    (is (search "Shabbat Shuvah" text))
    (is (search "Candles" text))
    (is (search "Havdalah" text))))



;;; When havdalah is said.

(defun heb (month day year)
  (absolute-from-hebrew (list month day year)))

(test shabbat-havdalah-defers-to-the-end-of-the-festival
  "Shabbat going out into Rosh HaShana gets no havdalah of its own."
  (let ((s (shabbat '(7 1 5787) :location *nyc*)))
    (is (equal '(9 12 2026) (shabbat-gregorian-date s)))
    (is (equal '(9 13 2026) (shabbat-havdalah-date s)))
    (is (at:timestamp= (shabbat-havdalah s)
                       (havdalah-at '(9 13 2026) *nyc*)))))

;;; OBSERVANCE.

(test observance-collects-the-whole-run
  (let ((o (observance '(1 15 5786) :location *nyc*)))
    (is (= 3 (length (observance-days o))))
    (is (equal '("Pesach" "Pesach II" "Shabbat")
               (mapcar #'observance-day-name (observance-days o))))
    (is (= (heb 1 15 5786) (observance-start o)))
    (is (= (heb 1 17 5786) (observance-end o)))))

(test observance-marks-which-nights-wait-for-nightfall
  (let ((o (observance '(1 15 5786) :location *nyc*)))
    (is (equal '(nil t nil)
               (mapcar (lambda (d)
                         (and (observance-day-candles-after-nightfall-p d) t))
                       (observance-days o))))))

(test observance-reads-only-on-shabbat
  "The shemittah table is indexed by Shabbatot, so a weekday yom tov has no
reading of its own."
  (let ((o (observance '(1 15 5786) :location *nyc*)))
    (destructuring-bind (thursday friday saturday) (observance-days o)
      (is (null (observance-day-reading thursday)))
      (is (null (observance-day-reading friday)))
      (is (not (null (observance-day-reading saturday)))))))

(test observance-from-a-weekday-finds-the-next-run
  (let ((o (observance (list 1 12 5786))))
    (is (= (heb 1 15 5786) (observance-start o)))))

(test observance-without-a-location-still-dates-the-run
  (let ((o (observance '(1 15 5786))))
    (is (= 3 (length (observance-days o))))
    (is (null (observance-havdalah o)))
    (is (equal (gregorian-from-absolute (heb 1 17 5786))
               (observance-havdalah-date o)))))

(test format-observance-names-each-day-and-one-havdalah
  (let* ((o (observance '(1 15 5786) :location *nyc*))
         (text (with-output-to-string (out) (format-observance o out))))
    (is (search "Pesach 15 Nisan 5786" text))
    (is (search "Pesach II 16 Nisan 5786" text))
    (is (search "Shabbat 17 Nisan 5786" text))
    (is (search "(after nightfall)" text))
    (is (= 1 (count #\Newline (subseq text (search "Havdalah" text)))))))
