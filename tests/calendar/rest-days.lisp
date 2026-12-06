;;;; rest-days.lisp --- Tests for calendar/rest-days.

(defpackage #:calendar/rest-days-tests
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
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:calendar/rest-days-tests)

(def-suite :calendar/rest-days
  :description "Festivals, rest days, and when candles and havdalah fall.")

(in-suite :calendar/rest-days)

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


(defun heb (month day year)
  (absolute-from-hebrew (list month day year)))

;;; Yom tov.

(test yom-tov-is-recognised
  (is (equal "Yom Kippur" (yom-tov (absolute-from-hebrew '(7 10 5787)))))
  (is (equal "Pesach" (yom-tov (absolute-from-hebrew '(1 15 5787)))))
  (is (null (yom-tov (absolute-from-hebrew '(9 25 5787))))))

(test second-day-is-diaspora-only
  "Yom tov sheni is not kept in Israel, but the second day of Rosh HaShana is."
  (let ((sukkot-ii (absolute-from-hebrew '(7 16 5787)))
        (rosh-hashana-ii (absolute-from-hebrew '(7 2 5787))))
    (is (equal "Sukkot II" (yom-tov sukkot-ii)))
    (is (null (yom-tov sukkot-ii :israel t)))
    (is (equal "Rosh HaShana II" (yom-tov rosh-hashana-ii :israel t)))))

(test yom-tov-p-is-a-boolean
  (is (eq t (yom-tov-p (absolute-from-hebrew '(7 10 5787)))))
  (is (eq nil (yom-tov-p (absolute-from-hebrew '(9 25 5787))))))


(test hebrew-month-name-distinguishes-the-adars
  "Month 12 is plain Adar in an ordinary year and Adar I in a leap year."
  (is (not (hebrew-leap-year 5786)))
  (is (equal "Adar" (hebrew-month-name 12 5786)))
  (is (hebrew-leap-year 5787))
  (is (equal "Adar I" (hebrew-month-name 12 5787)))
  (is (equal "Adar II" (hebrew-month-name 13 5787)))
  (is (equal "Tishri" (hebrew-month-name 7 5787))))


;;; Classifying a day.
;;;
;;; 5787 puts Rosh HaShana on Shabbat: 1 Tishri 5787 is Saturday 12 September
;;; 2026, so the two days of the festival run Saturday into Sunday.  5786 puts
;;; Pesach on a Thursday: 15 Nisan 5786 is Thursday 2 April 2026, and the two
;;; days of yom tov run straight on into Shabbat.

(test festival-day-reports-name-and-kind
  (multiple-value-bind (name kind) (festival-day (heb 7 10 5787))
    (is (equal "Yom Kippur" name))
    (is (eq :yom-tov kind)))
  (multiple-value-bind (name kind) (festival-day (heb 7 18 5787))
    (is (equal "Chol HaMoed Sukkot" name))
    (is (eq :chol-hamoed kind)))
  (is (null (festival-day (heb 9 25 5787)))))

(test chol-hamoed-is-not-a-rest-day
  "Work is permitted on chol hamoed, so it moves no candle lighting."
  (let ((a (heb 7 18 5787)))
    (is (chol-hamoed-p a))
    (is (null (yom-tov a)))
    (is (not (rest-day-p a)))))

(test hoshana-rabbah-is-chol-hamoed
  (is (equal "Hoshana Rabbah" (chol-hamoed (heb 7 21 5787)))))

(test israel-keeps-one-day-and-gains-chol-hamoed
  "The day the diaspora keeps as yom tov sheni is chol hamoed in Israel."
  (let ((a (heb 7 16 5787)))
    (is (equal "Sukkot II" (yom-tov a)))
    (is (null (yom-tov a :israel t)))
    (is (equal "Chol HaMoed Sukkot" (chol-hamoed a :israel t)))
    (is (rest-day-p a))
    (is (not (rest-day-p a :israel t)))))

(test shabbat-day-p-finds-saturdays
  (is (shabbat-day-p (heb 7 8 5787)))
  (is (not (shabbat-day-p (heb 7 9 5787)))))

(test rest-day-name-combines-shabbat-and-yom-tov
  (is (equal "Shabbat / Rosh HaShana" (rest-day-name (heb 7 1 5787))))
  (is (equal "Rosh HaShana II" (rest-day-name (heb 7 2 5787))))
  (is (equal "Shabbat" (rest-day-name (heb 7 8 5787))))
  (is (null (rest-day-name (heb 7 18 5787)))))

;;; Runs.

(test next-rest-day-never-looks-past-a-week
  "A weekday resolves to the coming Shabbat when no festival intervenes."
  (let ((wednesday (heb 7 5 5787)))
    (is (= (heb 7 8 5787) (next-rest-day wednesday)))))

(test next-rest-day-can-be-a-weekday-festival
  "15 Nisan 5786 is a Thursday, so it comes before the coming Shabbat."
  (let ((monday (heb 1 12 5786)))
    (is (= (heb 1 15 5786) (next-rest-day monday)))
    (is (not (shabbat-day-p (next-rest-day monday))))))

(test lone-shabbat-is-a-run-of-one
  (multiple-value-bind (start end) (observance-bounds (heb 7 8 5787))
    (is (= start end))))

(test shabbat-running-into-yom-tov-is-a-run-of-two
  (multiple-value-bind (start end) (observance-bounds (heb 7 1 5787))
    (is (= (heb 7 1 5787) start))
    (is (= (heb 7 2 5787) end))))

(test yom-tov-running-into-shabbat-is-a-run-of-three
  "Pesach 5786 falls Thursday, so Thursday, Friday and Shabbat are one run."
  (multiple-value-bind (start end) (observance-bounds (heb 1 15 5786))
    (is (= (heb 1 15 5786) start))
    (is (= (heb 1 17 5786) end))
    (is (= 2 (- end start)))))

(test a-run-is-found-from-any-day-inside-it
  (multiple-value-bind (start end) (observance-bounds (heb 1 17 5786))
    (is (= (heb 1 15 5786) start))
    (is (= (heb 1 17 5786) end))))

(test israel-shortens-the-run
  "In Israel Sukkot 5787 is Shabbat alone, not Shabbat and a second day."
  (multiple-value-bind (start end) (observance-bounds (heb 7 15 5787))
    (is (= 1 (- end start))))
  (multiple-value-bind (start end)
      (observance-bounds (heb 7 15 5787) :israel t)
    (is (= start end))))

;;; When candles are lit.

(test candles-before-sunset-after-an-ordinary-weekday
  (multiple-value-bind (time after-nightfall)
      (candle-lighting-for (heb 7 8 5787) *nyc*)
    (is (not after-nightfall))
    (is (at:timestamp= time
                       (candle-lighting-at (gregorian-from-absolute
                                            (1- (heb 7 8 5787)))
                                           *nyc*)))))

(test candles-after-nightfall-when-yom-tov-follows-shabbat
  "Kindling is prohibited on Shabbat, so the second day of Rosh HaShana is
lit from an existing flame after nightfall."
  (multiple-value-bind (time after-nightfall)
      (candle-lighting-for (heb 7 2 5787) *nyc*)
    (is (not (null after-nightfall)))
    (is (at:timestamp= time
                       (havdalah-at (gregorian-from-absolute (heb 7 1 5787))
                                    *nyc*)))))

(test candles-after-nightfall-on-the-second-day-of-yom-tov
  (multiple-value-bind (time after-nightfall)
      (candle-lighting-for (heb 1 16 5786) *nyc*)
    (declare (ignore time))
    (is (not (null after-nightfall)))))

(test shabbat-candles-stay-before-sunset-even-after-yom-tov
  "Eruv tavshilin: when yom tov falls on Friday, Shabbat candles still go
before sunset, not after nightfall."
  (let ((shabbat (heb 1 17 5786)))
    (is (yom-tov-p (1- shabbat)))
    (multiple-value-bind (time after-nightfall)
        (candle-lighting-for shabbat *nyc*)
      (is (not after-nightfall))
      (is (at:timestamp= time
                         (candle-lighting-at (gregorian-from-absolute
                                              (1- shabbat))
                                             *nyc*))))))

;;; When havdalah is said.

(test havdalah-is-said-once-at-the-end-of-a-run
  "Every day of the Pesach run gives the same havdalah, on the last day."
  (let ((expected (havdalah-at (gregorian-from-absolute (heb 1 17 5786)) *nyc*)))
    (dolist (day (list (heb 1 15 5786) (heb 1 16 5786) (heb 1 17 5786)))
      (multiple-value-bind (time date) (havdalah-for day *nyc*)
        (is (at:timestamp= expected time))
        (is (equal (gregorian-from-absolute (heb 1 17 5786)) date))))))
