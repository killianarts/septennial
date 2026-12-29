;;;; chart.lisp --- Tests for septennial/chart and septennial/festivals.
;;;;
;;;; The author's chart for 5783-5789 is the oracle: the festival rule and
;;;; the placement have to give it back.  Other cycles have no oracle, so
;;;; they are held to the rules the author stated instead.

(defpackage #:septennial/chart-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:test)
  (:import-from #:calendar
                #:absolute-from-hebrew)
  (:import-from #:septennial
                #:*reference-cycle*
                #:chart-round-slots
                #:chart-rounds
                #:chart-seder-date
                #:chart-slot-absolute
                #:chart-slot-festival
                #:chart-slot-sedarim
                #:cycle-start-year
                #:festival-lectionary
                #:festival-maftir
                #:festival-prophets
                #:festival-psalms
                #:festival-shabbat
                #:occasion-haftarah
                #:occasions-on
                #:shemittah-chart
                #:shemittah-reading
                #:torah-reading-seder)
  (:import-from #:septennial/visualization
                #:format-chart-html))

(in-package #:septennial/chart-tests)

(def-suite :septennial/chart
  :description "The reading chart, for the author's cycle and others.")

(in-suite :septennial/chart)

(defun heb (month day year) (absolute-from-hebrew (list month day year)))

(defun chart-seder-p (day)
  "True when the author's chart reads a seder on DAY."
  (some #'torah-reading-seder (shemittah-reading day)))

;;; The festival rule.

(test festival-rule-matches-the-chart
  "Every Shabbat of 5783-5789 reads a festival portion exactly when
FESTIVAL-SHABBAT says so -- except 29 Shevat 5788.  That is Shabbat
Shekalim by the usual rule, the only year the chart has none, and it reads
sedarim 88 and 89 there instead."
  (let ((shekalim-5788 (heb 11 29 5788)))
    (is (equal '("Shabbat Shekalim") (festival-shabbat shekalim-5788)))
    (loop for day from (heb 7 6 5783) to (heb 6 28 5789) by 7
          unless (= day shekalim-5788)
            do (is (eq (null (chart-seder-p day))
                       (not (null (festival-shabbat day))))
                   "~a: chart seder ~a, rule ~a"
                   day (chart-seder-p day) (festival-shabbat day)))))

(test festival-names
  (is (equal '("Rosh Chodesh Nisan" "Shabbat HaChodesh") (festival-shabbat (heb 1 1 5789))))
  (is (equal '("Shabbat Zachor") (festival-shabbat (heb 12 11 5786))))
  (is (equal '("Shavuot II") (festival-shabbat (heb 3 7 5783))))
  ;; Rosh Chodesh Tevet in Chanukah keeps the seder.
  (is (null (festival-shabbat (heb 9 30 5783))))
  (is (null (festival-shabbat (heb 7 13 5783)))))

(test occasions-match-the-chart
  (is (member "Shabbat Shuvah" (occasions-on (heb 7 6 5783)) :test #'string=))
  (is (member "Shabbat HaGadol" (occasions-on (heb 1 10 5786)) :test #'string=))
  (is (member "Shabbat Mevarchim" (occasions-on (heb 9 23 5783)) :test #'string=))
  (is (equal '("Shabbat Chazon" "3rd Sabbath of Penitence")
             (occasions-on (heb 5 4 5786))))
  (is (member "7th Sabbath of Consolation" (occasions-on (heb 6 23 5786))
              :test #'string=)))

;;; The author's cycle.

(test cycles-are-seven-years-after-shemittah
  (is (= 5783 (cycle-start-year 5783)))
  (is (= 5783 (cycle-start-year 5789)))
  (is (= 5790 (cycle-start-year 5790))))

(test reference-cycle-is-rebuilt
  "Rebuilding 5783-5789 gives back every date in the chart, except the
four sedarim moved to make room for Shabbat Shekalim 5788."
  (let ((chart (shemittah-chart *reference-cycle*))
        (moved '(86 87 88 89)))
    (loop for round from 1 to 2
          do (loop for n from 1 to 175
                   for built = (chart-seder-date chart round n)
                   for start = (if (= round 1) (heb 7 6 5783) (heb 1 3 5786))
                   for end = (if (= round 1) (heb 12 4 5786) (heb 6 28 5789))
                   for chart-day = (loop for day from start to end by 7
                                         when (member n (shemittah-reading day)
                                                      :key #'torah-reading-seder)
                                           return day)
                   unless (and (= round 2) (member n moved))
                     do (is (eql chart-day built)
                            "round ~d seder ~d: chart ~a, built ~a"
                            round n chart-day built)))))

;;; Other cycles, held to the author's rules.

(defparameter *cycles* '(5776 5790 5797 5804)
  "A spread of cycles with differing leap years and festival weekdays.")

(defun check-round (slots start-month year)
  "Assert the rules on one round's SLOTS."
  (let* ((readings (remove-if-not #'chart-slot-sedarim slots))
         (first-day (chart-slot-absolute (first readings))))
    ;; Seder 1 alone on the first Shabbat of the month that reads a seder.
    (is (equal '(1) (chart-slot-sedarim (first readings))))
    (is (= first-day
           (loop for day from (heb start-month 1 year)
                 when (and (= 6 (mod day 7)) (null (festival-shabbat day)))
                   return day)))
    ;; Seder 175 alone on the last Shabbat of the round that reads one.
    (is (equal '(175) (chart-slot-sedarim (car (last readings)))))
    ;; Every seder once, in order, one or two to a Shabbat.
    (is (equal (loop for n from 1 to 175 collect n)
               (mapcan (lambda (slot) (copy-list (chart-slot-sedarim slot))) readings)))
    (is (every (lambda (slot) (<= 1 (length (chart-slot-sedarim slot)) 2)) readings))
    ;; No seder on a festival Shabbat, and no ordinary Shabbat left empty.
    (is (every (lambda (slot)
                 (if (chart-slot-festival slot)
                     (null (chart-slot-sedarim slot))
                     (chart-slot-sedarim slot)))
               slots))))

(test generated-cycles-obey-the-rules
  (dolist (year *cycles*)
    (destructuring-bind (round-1 round-2) (chart-rounds (shemittah-chart year))
      (check-round (chart-round-slots round-1) 7 year)
      (check-round (chart-round-slots round-2) 1 (+ year 3)))))

(test sedarim-stay-in-their-month
  "Each seder falls within about a month of where the chart puts it.
Leap years are the exception the author warned of: in 5776 the extra Adar
runs the sedarim early, and Nisan has two free Shabbatot, so seder 25 is
read on 16 Adar II, a month and a day before its place in the chart."
  (dolist (year *cycles*)
    (let ((chart (shemittah-chart year)))
      (loop for round from 1 to 2
            do (loop for n from 2 to 174
                     for drift = (abs (- (septennial/chart::round-position
                                          (chart-seder-date chart round n) year round)
                                         (aref (septennial/chart::reference-targets round) n)))
                     do (is (<= drift 1.1)
                            "~d round ~d seder ~d drifts ~,2f months" year round n drift))))))

(test rosh-hashana-on-shabbat-starts-a-week-later
  "Reading 1 is on the first Shabbat of Tishri that is not a festival."
  (let ((year (loop for y from 5741 by 7
                    when (= 6 (mod (heb 7 1 y) 7)) return y)))
    (is (= (+ 7 (heb 7 1 year))
           (chart-seder-date (shemittah-chart year) 1 1)))))

;;; Output.

(test html-lays-out-every-seder
  (let* ((chart (shemittah-chart 5790))
         (html (with-output-to-string (out) (format-chart-html chart out)))
         (pairs (loop for round in (chart-rounds chart)
                      sum (count 2 (chart-round-slots round)
                                 :key (lambda (slot) (length (chart-slot-sedarim slot)))))))
    (is (search "<table>" html))
    (is (search "Septennial cycle 5790–5796" html))
    ;; 175 opens and closes the table, and seder 1 of the next round ends it.
    (is (= 2 (count-matches html "<b>175 –")))
    (is (= 2 (count-matches html "<b>001 –")))
    (is (= 1 (count-matches html "<b>100 –")))
    ;; Sedarim read together share one date cell, which spans more than two
    ;; rows when a festival of the other round falls between them.
    (is (= pairs (count-matches html "rowspan=")))))

(test festival-rows-carry-the-festivals-readings
  "A festival's row holds its Torah, maftir, psalm and haftarah, so the
chart needs no other for the special readings."
  (let ((html (with-output-to-string (out)
                (format-chart-html (shemittah-chart 5783) out))))
    (dolist (text '("Maftir: Deuteronomy 25:17 - 25:19" "Psalms 109"
                    "I Samuel 15:1 - 15:34" ; Zachor
                    "Isaiah 66:1 - 66:24"   ; Rosh Chodesh
                    "Zechariah 14:1 - 14:21" ; Sukkot
                    "Maftir: Numbers 28:16 - 28:25"))
      (is (search text html) "~a missing" text))))

(test festival-readings-take-the-first-reading-of-the-lectionary
  (is (equal "Zechariah 14:1 - 14:21" (festival-prophets "Sukkot")))
  (is (equal "I Kings 8:2 - 8:21" (festival-prophets "Sukkot II")))
  (is (equal "I Kings 8:54 - 8:66" (festival-prophets "Shemini Atzeret")))
  (is (equal "II Kings 11:17 - 12:17" (festival-prophets "Shabbat Shekalim")))
  (is (equal "Psalms 49" (festival-psalms "Shabbat Shekalim")))
  (is (null (festival-psalms "Rosh HaShana")))
  (is (equal "Numbers 28:16 - 28:25" (festival-maftir "Pesach")))
  ;; Prose is not a reference.
  (is (null (festival-maftir "Shabbat Shekalim")))
  (is (null (festival-maftir "Chol HaMoed Sukkot")))
  (is (null (festival-prophets "Hoshana Rabbah"))))

(test haftarah-swaps-of-shabbatot-that-keep-their-seder
  (is (equal "Hosea 14:2 - 14:10; Micah 7:18 - 7:20" (occasion-haftarah "Shabbat Shuvah")))
  (is (equal "Malachi 3:4 - 3:24" (occasion-haftarah "Shabbat HaGadol")))
  (is (equal "Isaiah 1:1 - 1:27" (occasion-haftarah "Shabbat Chazon")))
  (is (equal (occasion-haftarah "Shabbat Chazon")
             (occasion-haftarah "3rd Sabbath of Penitence")))
  (is (equal (occasion-haftarah "Shabbat Nachamu")
             (occasion-haftarah "1st Sabbath of Consolation")))
  (is (equal "Isaiah 61:10 - 63:9" (occasion-haftarah "7th Sabbath of Consolation")))
  (is (null (occasion-haftarah "Shabbat Mevarchim"))))

(test chart-prints-the-haftarah-swaps
  (let ((html (with-output-to-string (out)
                (format-chart-html (shemittah-chart 5783) out))))
    (is (search "*Malachi 3:4 - 3:24 (Shabbat HaGadol)" html))
    (is (search "*Isaiah 1:1 - 1:27 (Shabbat Chazon)" html))
    (is (search "*Isaiah 40:1 - 40:26 (Shabbat Nachamu)" html))))

(defun count-matches (string pattern)
  (loop for start = 0 then (+ found (length pattern))
        for found = (search pattern string :start2 start)
        while found
        count t))

;;; The festival lectionary.

(test every-festival-has-its-lectionary-entry
  "Each festival FESTIVAL-SHABBAT can name finds its lectionary occasions,
each with a Torah portion and a haftarah -- except Hoshana Rabbah, which
never falls on Shabbat and which the lectionary gives no haftarah."
  (dolist (mapping septennial:*festival-lectionary-occasions*)
    (destructuring-bind (name &rest occasions) mapping
      (let ((entries (festival-lectionary name)))
        (is (= (length occasions) (length entries)) "~a: ~a" name occasions)
        (dolist (entry entries)
          (is (plusp (length (getf entry :torah))) "~a has no Torah" name)
          (unless (string= name "Hoshana Rabbah")
            (is (getf entry :haftarah) "~a has no haftarah" name)))))))

(test lectionary-entries-read-as-the-author-wrote
  (let ((zachor (first (festival-lectionary "Shabbat Zachor"))))
    (is (equal "Deuteronomy 24:19 - 25:19" (getf zachor :torah)))
    (is (equal "Deuteronomy 25:17 - 25:19" (getf zachor :maftir)))
    (is (equal "Psalms 109" (getf zachor :psalms)))
    (is (equal '("Sephardim: I Samuel 15:1 - 15:34" "Ashkenazim: I Samuel 15:2 - 15:34")
               (getf zachor :haftarah)))
    (is (= 7 (length (getf zachor :aliyot)))))
  ;; Any Rosh Chodesh, and both Yom Kippur readings.
  (is (equal "Numbers 27:15 - 28:25"
             (getf (first (festival-lectionary "Rosh Chodesh Iyyar")) :torah)))
  (is (equal '("Shabbat Yom Kippur morning" "Yom Kippur afternoon")
             (mapcar (lambda (e) (getf e :occasion)) (festival-lectionary "Yom Kippur")))))
