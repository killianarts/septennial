;;;; rest-days.lisp --- Festivals, rest days, and when they begin and end.
;;;;
;;;; A "rest day" here is a day on which work is prohibited: Shabbat, or one
;;;; of the yom tov days in *FESTIVAL-DAYS*.  Rest days come in contiguous
;;;; runs -- a lone Shabbat, the two days of Rosh HaShana, or Thursday and
;;;; Friday of a diaspora yom tov running straight into Shabbat -- and it is
;;;; the run, not the day, that determines the times:
;;;;
;;;;   * Candles are lit before every rest day, but not always at the same
;;;;     hour.  See CANDLE-LIGHTING-FOR.
;;;;   * Havdalah is said once, at the end of the whole run.  A yom tov
;;;;     beginning as Shabbat ends does not get one in between.
;;;;
;;;; Chol hamoed is carried here too, since it is part of the shape of a
;;;; festival, but it is not a rest day and does not move any time.  The
;;;; workday holidays -- Chanukah, Purim, Rosh Chodesh, the minor fasts --
;;;; belong to CALENDAR/HOLIDAYS.

(uiop:define-package #:calendar/rest-days
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month)
  (:import-from #:calendar/gregorian
                #:gregorian-from-absolute)
  (:import-from #:calendar/hebrew
                #:hebrew-from-absolute)
  (:import-from #:calendar/solar
                #:*default-candle-minutes*
                #:*default-havdalah-opinion*
                #:candle-lighting-at
                #:havdalah-at)
  (:export #:*israel*
           #:*festival-days*
           ;; Classifying a day.
           #:festival-day
           #:yom-tov
           #:yom-tov-p
           #:chol-hamoed
           #:chol-hamoed-p
           #:shabbat-day-p
           #:rest-day-p
           #:rest-day-name
           ;; Runs of rest days.
           #:next-rest-day
           #:observance-bounds
           #:candle-lighting-for
           #:havdalah-for))

(in-package #:calendar/rest-days)

(defvar *israel* nil
  "True to keep one day of yom tov, as in Israel, rather than two.")

;;; Festivals.
;;;
;;; Every festival day sits on a fixed Hebrew date, so none of this needs a
;;; search: a lookup on (month . day) suffices.  What varies is the custom.
;;; Yom tov sheni shel galuyot -- the second day of each festival -- is kept
;;; outside Israel only, and the day it displaces is chol hamoed in Israel,
;;; so some dates carry two entries and SCOPE picks between them.  The two
;;; days of Rosh HaShana are kept everywhere and are both :BOTH.
;;;
;;; None of the festival months here (Nisan, Sivan, Tishri) is affected by
;;; the leap-year Adar, so the (month . day) key is unambiguous.

(defparameter *festival-days*
  '(;; Tishri.
    ((7 .  1) "Rosh HaShana"        :yom-tov     :both)
    ((7 .  2) "Rosh HaShana II"     :yom-tov     :both)
    ((7 . 10) "Yom Kippur"          :yom-tov     :both)
    ((7 . 15) "Sukkot"              :yom-tov     :both)
    ((7 . 16) "Sukkot II"           :yom-tov     :diaspora)
    ((7 . 16) "Chol HaMoed Sukkot"  :chol-hamoed :israel)
    ((7 . 17) "Chol HaMoed Sukkot"  :chol-hamoed :both)
    ((7 . 18) "Chol HaMoed Sukkot"  :chol-hamoed :both)
    ((7 . 19) "Chol HaMoed Sukkot"  :chol-hamoed :both)
    ((7 . 20) "Chol HaMoed Sukkot"  :chol-hamoed :both)
    ((7 . 21) "Hoshana Rabbah"      :chol-hamoed :both)
    ((7 . 22) "Shemini Atzeret"     :yom-tov     :both)
    ((7 . 23) "Simchat Torah"       :yom-tov     :diaspora)
    ;; Nisan.
    ((1 . 15) "Pesach"              :yom-tov     :both)
    ((1 . 16) "Pesach II"           :yom-tov     :diaspora)
    ((1 . 16) "Chol HaMoed Pesach"  :chol-hamoed :israel)
    ((1 . 17) "Chol HaMoed Pesach"  :chol-hamoed :both)
    ((1 . 18) "Chol HaMoed Pesach"  :chol-hamoed :both)
    ((1 . 19) "Chol HaMoed Pesach"  :chol-hamoed :both)
    ((1 . 20) "Chol HaMoed Pesach"  :chol-hamoed :both)
    ((1 . 21) "Pesach VII"          :yom-tov     :both)
    ((1 . 22) "Pesach VIII"         :yom-tov     :diaspora)
    ;; Sivan.
    ((3 .  6) "Shavuot"             :yom-tov     :both)
    ((3 .  7) "Shavuot II"          :yom-tov     :diaspora))
  "Festival days as (HEBREW-MONTH . DAY) NAME KIND SCOPE.
KIND is :YOM-TOV, on which work is prohibited, or :CHOL-HAMOED, on which
it is not.  SCOPE is :BOTH, :DIASPORA or :ISRAEL.")

(defun scope-applies-p (scope israel)
  (ecase scope
    (:both t)
    (:diaspora (not israel))
    (:israel israel)))

(defun festival-day (absolute &key (israel *israel*))
  "(VALUES NAME KIND) for the festival falling on ABSOLUTE, or NIL.
KIND is :YOM-TOV or :CHOL-HAMOED.  With ISRAEL, one day of yom tov is
kept rather than two."
  (let* ((hebrew (hebrew-from-absolute absolute))
         (key (cons (extract-month hebrew) (extract-day hebrew))))
    (dolist (entry *festival-days*)
      (destructuring-bind (day-key name kind scope) entry
        (when (and (equal key day-key) (scope-applies-p scope israel))
          (return (values name kind)))))))

(defun yom-tov (absolute &key (israel *israel*))
  "Name of the yom tov falling on ABSOLUTE, or NIL.
Chol hamoed is not yom tov; see FESTIVAL-DAY for that."
  (multiple-value-bind (name kind) (festival-day absolute :israel israel)
    (when (eq kind :yom-tov) name)))

(defun yom-tov-p (absolute &key (israel *israel*))
  "True when ABSOLUTE is a yom tov."
  (and (yom-tov absolute :israel israel) t))

(defun chol-hamoed (absolute &key (israel *israel*))
  "Name of the chol hamoed day falling on ABSOLUTE, or NIL."
  (multiple-value-bind (name kind) (festival-day absolute :israel israel)
    (when (eq kind :chol-hamoed) name)))

(defun chol-hamoed-p (absolute &key (israel *israel*))
  "True when ABSOLUTE is chol hamoed."
  (and (chol-hamoed absolute :israel israel) t))

;;; Rest days.
;;;
;;; Absolute date 1 is a Monday, so Saturday is 6 modulo 7 -- the same
;;; convention KDAY-ON-OR-BEFORE uses.

(defun shabbat-day-p (absolute)
  "True when ABSOLUTE is a Saturday."
  (= 6 (mod absolute 7)))

(defun rest-day-p (absolute &key (israel *israel*))
  "True when work is prohibited on ABSOLUTE: Shabbat or yom tov."
  (or (shabbat-day-p absolute)
      (yom-tov-p absolute :israel israel)))

(defun rest-day-name (absolute &key (israel *israel*))
  "Name of the rest day on ABSOLUTE, or NIL.
A yom tov falling on Shabbat is named as both, e.g. \"Shabbat / Pesach\"."
  (let ((shabbat (shabbat-day-p absolute))
        (festival (yom-tov absolute :israel israel)))
    (cond ((and shabbat festival) (format nil "Shabbat / ~a" festival))
          (shabbat "Shabbat")
          (festival festival))))

(defun next-rest-day (absolute &key (israel *israel*))
  "First rest day on or after ABSOLUTE.
Shabbat recurs weekly, so this never looks more than six days ahead."
  (loop for day from absolute to (+ absolute 7)
        when (rest-day-p day :israel israel) return day))

(defun observance-bounds (absolute &key (israel *israel*))
  "(VALUES START END) of the contiguous run of rest days containing ABSOLUTE.
ABSOLUTE must itself be a rest day."
  (let ((start absolute)
        (end absolute))
    (loop while (rest-day-p (1- start) :israel israel) do (decf start))
    (loop while (rest-day-p (1+ end) :israel israel) do (incf end))
    (values start end)))

;;; The times.

(defun candle-lighting-for (absolute location
                            &key (minutes *default-candle-minutes*)
                              (opinion *default-havdalah-opinion*)
                              (israel *israel*))
  "(VALUES TIME AFTER-NIGHTFALL-P) for the candles ushering in rest day
ABSOLUTE at LOCATION.

Candles are normally lit MINUTES before sunset on the eve.  They cannot be
lit on a day when kindling is already prohibited, so when a yom tov follows
straight on from Shabbat or from an earlier yom tov, they are lit after
nightfall instead, from a flame already burning; AFTER-NIGHTFALL-P says
which rule applied.

Shabbat is the exception that stays put.  Even when the eve is itself yom
tov -- a Friday yom tov running into Shabbat -- the candles go before
sunset, the cooking having been prepared by eruv tavshilin."
  (let* ((erev (1- absolute))
         (erev-date (gregorian-from-absolute erev))
         (after-nightfall (and (not (shabbat-day-p absolute))
                               (rest-day-p erev :israel israel))))
    (values (if after-nightfall
                (havdalah-at erev-date location :opinion opinion)
                (candle-lighting-at erev-date location :minutes minutes))
            after-nightfall)))

(defun havdalah-for (absolute location
                     &key (opinion *default-havdalah-opinion*)
                       (israel *israel*))
  "(VALUES TIME DATE) of the havdalah ending the run of rest days containing
ABSOLUTE.  DATE is the Gregorian day it falls on, which is the last day of
the run and so not always ABSOLUTE itself."
  (multiple-value-bind (start end) (observance-bounds absolute :israel israel)
    (declare (ignore start))
    (let ((date (gregorian-from-absolute end)))
      (values (havdalah-at date location :opinion opinion) date))))
