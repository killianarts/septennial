;;;; festivals.lisp --- The festivals that interrupt the seder, and their readings.
;;;;
;;;; A festival reading replaces the seder on the Shabbatot FESTIVAL-SHABBAT
;;;; names, and the seder is read the week after.  Festivals on a weekday
;;;; have readings of their own, WEEKDAY-FESTIVAL, and move nothing.  The
;;;; readings come from the author's festival lectionary,
;;;; lectionary-data.lisp.

(uiop:define-package #:septennial/festivals
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:kday-on-or-before)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-from-absolute
                #:hebrew-leap-year
                #:hebrew-month-name)
  (:import-from #:calendar/rest-days
                #:festival-day)
  (:import-from #:septennial/lectionary-data
                #:*festival-lectionary*)
  (:export #:festival-shabbat
           #:*festival-shabbat-readings*
           #:festival-reading
           #:festival-shabbat-readings
           #:*festival-lectionary*
           #:*festival-lectionary-occasions*
           #:festival-lectionary
           #:festival-maftir
           #:festival-psalms
           #:festival-prophets
           #:occasion-haftarah
           #:*weekday-festival-occasions*
           #:weekday-festival
           #:weekday-festival-lectionary
           #:weekday-festival-reading
           #:occasions-on))

(in-package #:septennial/festivals)

(defun saturday-p (absolute)
  (= 6 (mod absolute 7)))

(defun hebrew-year-of (absolute)
  (extract-year (hebrew-from-absolute absolute)))


;;; Shabbatot whose seder is replaced.
;;;
;;; Checked against the chart: on every Shabbat of 5783-5789 it reads a
;;; festival portion exactly when one of these applies.  Rosh Chodesh Tevet
;;; falls in Chanukah, and there the chart keeps the seder.

(defun rosh-chodesh (absolute)
  "Name of the Rosh Chodesh falling on ABSOLUTE, or NIL.
The thirtieth of a month is the first day of the next month's."
  (let* ((hebrew (hebrew-from-absolute absolute))
         (day (extract-day hebrew)))
    (when (or (= day 1) (= day 30))
      (let ((month (if (= day 30)
                       (hebrew-from-absolute (1+ absolute))
                       hebrew)))
        (format nil "Rosh Chodesh ~a"
                (hebrew-month-name (extract-month month)
                                   (extract-year month)))))))

(defun chanukah-p (absolute)
  (let ((start (absolute-from-hebrew
                (list 9 25 (hebrew-year-of absolute)))))
    (<= start absolute (+ start 7))))

(defun adar (year)
  "The Adar that Purim falls in: Adar II in a leap year."
  (if (hebrew-leap-year year) 13 12))

(defun four-parshiyot (year)
  "Alist of (ABSOLUTE . NAME) for Shekalim, Zachor, Parah and HaChodesh in
Hebrew YEAR."
  (let* ((adar (adar year))
         (hachodesh (kday-on-or-before (absolute-from-hebrew (list 1 1 year)) 6)))
    (list (cons (kday-on-or-before (absolute-from-hebrew (list adar 1 year)) 6)
                "Shabbat Shekalim")
          (cons (kday-on-or-before (absolute-from-hebrew (list adar 13 year)) 6)
                "Shabbat Zachor")
          (cons (- hachodesh 7) "Shabbat Parah")
          (cons hachodesh "Shabbat HaChodesh"))))

(defun festival-shabbat (absolute)
  "Names of the festival readings replacing the seder on the Shabbat
ABSOLUTE, or NIL when the seder is read.

These are yom tov and chol hamoed, kept as outside Israel; Rosh Chodesh,
except in Chanukah; and Shekalim, Zachor, Parah and HaChodesh."
  (when (saturday-p absolute)
    (let ((festival (festival-day absolute :israel nil))
          (rosh-chodesh (rosh-chodesh absolute))
          (parsha (cdr (assoc absolute (four-parshiyot (hebrew-year-of absolute))))))
      (remove nil
              (list festival
                    (and rosh-chodesh (not festival) (not (chanukah-p absolute))
                         rosh-chodesh)
                    parsha)))))

(defparameter *festival-shabbat-readings*
  '(("Rosh HaShana"       . "Genesis 21:1 - 21:34")
    ("Yom Kippur"         . "Leviticus 16:1 - 16:34")
    ("Sukkot"             . "Leviticus 22:26 - 23:44")
    ("Sukkot II"          . "Leviticus 22:26 - 23:44")
    ("Chol HaMoed Sukkot" . "Exodus 33:12 - 34:26")
    ("Hoshana Rabbah"     . "Numbers 29:29 - 29:34")
    ("Shemini Atzeret"    . "Deuteronomy 14:22 - 16:17")
    ("Simchat Torah"      . "Deuteronomy 33:1 - 34:12; Genesis 1:1 - 2:3")
    ("Pesach"             . "Exodus 12:14 - 12:51")
    ("Pesach II"          . "Leviticus 22:26 - 23:44")
    ("Chol HaMoed Pesach" . "Exodus 33:12 - 34:26")
    ("Pesach VII"         . "Exodus 13:17 - 15:26")
    ("Pesach VIII"        . "Deuteronomy 14:22 - 16:17")
    ("Shavuot"            . "Exodus 19:1 - 20:23")
    ("Shavuot II"         . "Deuteronomy 14:22 - 16:17")
    ("Rosh Chodesh"       . "Numbers 27:15 - 28:25")
    ("Shabbat Shekalim"   . "Exodus 30:1 - 30:38")
    ("Shabbat Zachor"     . "Deuteronomy 24:19 - 25:19")
    ("Shabbat Parah"      . "Numbers 19:1 - 20:13")
    ("Shabbat HaChodesh"  . "Exodus 11:1 - 12:28"))
  "Torah reading for each festival FESTIVAL-SHABBAT names, when it falls on
Shabbat, from the author's festival lectionary at
https://betemunah.org/festivals.html.  Any Rosh Chodesh matches the
\"Rosh Chodesh\" entry.  Shabbat HaChodesh takes the lectionary's triennial
portion, the one the chart reads.")

(defun festival-reading (name)
  "Torah reading for the festival NAME on Shabbat, or NIL."
  (cdr (or (assoc name *festival-shabbat-readings* :test #'string=)
           (and (eql 0 (search "Rosh Chodesh" name))
                (assoc "Rosh Chodesh" *festival-shabbat-readings* :test #'string=)))))

(defparameter *festival-lectionary-occasions*
  '(("Rosh HaShana"       "Shabbat Rosh Hashanah, first day")
    ("Yom Kippur"         "Shabbat Yom Kippur morning" "Yom Kippur afternoon")
    ("Sukkot"             "Shabbat & Succoth first or second day")
    ("Sukkot II"          "Shabbat & Succoth first or second day")
    ("Chol HaMoed Sukkot" "Intermediate Shabbat during Succoth")
    ("Hoshana Rabbah"     "Hoshana Raba")
    ("Shemini Atzeret"    "Shabbat Shemini Atzeret")
    ("Simchat Torah"      "Simchat Torah Morning")
    ("Pesach"             "Shabbat Pesach First Day")
    ("Pesach II"          "Pesach, second day")
    ("Chol HaMoed Pesach" "Pesach Shabbat of the Intermediate Days")
    ("Pesach VII"         "Pesach, 7th day")
    ("Pesach VIII"        "Sabbath Pesach, 8th day")
    ("Shavuot"            "Shabuot, first day")
    ("Shavuot II"         "Shabbat Shabuot, second day")
    ("Rosh Chodesh"       "Shabbat & Rosh Chodesh")
    ("Shabbat Shekalim"   "Shabbat Shekalim")
    ("Shabbat Zachor"     "Shabbat Zakhor")
    ("Shabbat Parah"      "Shabbat Parah")
    ("Shabbat HaChodesh"  "Shabbat Ha-Chodesh"))
  "For each festival FESTIVAL-SHABBAT names, the lectionary occasions read
when it falls on Shabbat.  Any Rosh Chodesh matches the \"Rosh Chodesh\"
entry.")

(defun festival-lectionary (name)
  "The lectionary entries read for the festival NAME on Shabbat, as plists;
NIL when the lectionary has none."
  (let ((occasions (rest (or (assoc name *festival-lectionary-occasions* :test #'string=)
                             (and (eql 0 (search "Rosh Chodesh" name))
                                  (assoc "Rosh Chodesh" *festival-lectionary-occasions*
                                         :test #'string=))))))
    (loop for occasion in occasions
          for entry = (find occasion *festival-lectionary*
                            :key (lambda (e) (getf e :occasion)) :test #'string=)
          when entry collect entry)))

(defun festival-shabbat-readings (absolute)
  "List of (NAME . TORAH-READING) for the festival readings replacing the
seder on the Shabbat ABSOLUTE, or NIL when the seder is read."
  (mapcar (lambda (name) (cons name (festival-reading name)))
          (festival-shabbat absolute)))

;;; The readings beside a festival's Torah, as the chart prints them.
;;;
;;; The lectionary lists a haftarah as a list of lines: Sephardi and Ashkenazi
;;; variants, readings of another day, and sometimes a note.  The chart
;;; reads the Sephardi one, as the author's does.

(defun scripture-p (string)
  "True when STRING is a bare reference such as \"Numbers 28:16 - 28:25\":
it ends in a digit and has nothing but reference punctuation after its
first digit."
  (let ((digit (position-if #'digit-char-p string)))
    (and digit
         (digit-char-p (char string (1- (length string))))
         (every (lambda (c) (or (digit-char-p c) (find c ":-, ;+")))
                (subseq string digit)))))

(defun strip-label (line)
  "LINE without a leading label such as \"Sephardim: \"."
  (let ((colon (search ": " line)))
    (if (and colon (notany #'digit-char-p (subseq line 0 colon)))
        (subseq line (+ colon 2))
        line)))

(defun haftarah-reading (entry &optional name)
  "The haftarah of the lectionary ENTRY as one string, or NIL: its first
line, and the lines after one ending in a semicolon.  Of Sukkot's two
readings, the first day's is for NAME \"Sukkot\" and the second's for
\"Sukkot II\"."
  (let ((second-day (and name (search "II" name)))
        (parts '()))
    (flet ((continues-p (line)
             (let ((line (string-right-trim " " line)))
               (and (plusp (length line))
                    (char= #\; (char line (1- (length line))))))))
      (loop for (line . more) on (remove-if (lambda (line)
                                              (eql 0 (search (if second-day
                                                                 "If first day"
                                                                 "If second day")
                                                             line)))
                                            (getf entry :haftarah))
            do (push (string-right-trim "; " (strip-label line)) parts)
            while (and more (continues-p line))))
    (when parts
      (format nil "~{~a~^; ~}" (nreverse parts)))))

(defun first-entry-with (key name)
  (loop for entry in (festival-lectionary name)
        for value = (getf entry key)
        when (and value (plusp (length value))) return entry))

(defun festival-maftir (name)
  "The maftir of the festival NAME on Shabbat when it is a reference, or NIL."
  (let ((maftir (getf (first (festival-lectionary name)) :maftir)))
    (and maftir (scripture-p maftir) maftir)))

(defun festival-psalms (name)
  "The psalm the lectionary gives the festival NAME on Shabbat, or NIL."
  (getf (first-entry-with :psalms name) :psalms))

(defun festival-prophets (name)
  "The haftarah the lectionary gives the festival NAME on Shabbat, or NIL."
  (let ((entry (first-entry-with :haftarah name)))
    (and entry (haftarah-reading entry name))))

(defparameter *occasion-haftarah-entries*
  '(("Shabbat Shuvah"  . "Shabbat Shuvah")
    ("Shabbat HaGadol" . "Shabbat Ha-Gadol")
    ("1st Sabbath of Penitence" . "Shabbat immediately after 17th of Tammuz")
    ("2nd Sabbath of Penitence" . "Last Shabbat of Tammuz")
    ("3rd Sabbath of Penitence" . "Shabbat before Tisha")
    ("Shabbat Chazon"  . "Shabbat before Tisha")
    ("Shabbat Nachamu" . "1st Shabbat of Consolation")
    ("1st Sabbath of Consolation" . "1st Shabbat of Consolation")
    ("2nd Sabbath of Consolation" . "2nd Shabbat of Consolation")
    ("3rd Sabbath of Consolation" . "3rd Shabbat of Consolation")
    ("4th Sabbath of Consolation" . "4th Shabbat of Consolation")
    ("5th Sabbath of Consolation" . "5th Shabbat of Consolation")
    ("6th Sabbath of Consolation" . "6th Shabbat of Consolation")
    ("7th Sabbath of Consolation" . "7th Shabbat of Consolation"))
  "For each name OCCASIONS-ON gives a Shabbat that keeps its seder but
changes its haftarah, the start of its lectionary occasion.")

(defun occasion-haftarah (name)
  "The haftarah that replaces the seder's on a Shabbat OCCASIONS-ON names
NAME, or NIL when it does not replace it."
  (let* ((prefix (cdr (assoc name *occasion-haftarah-entries* :test #'string=)))
         (entry (and prefix
                     (find-if (lambda (e) (eql 0 (search prefix (getf e :occasion))))
                              *festival-lectionary*))))
    (and entry (haftarah-reading entry))))

;;; Festival readings on weekdays.
;;;
;;; These do not touch the seder: it is read on Shabbat whatever happened
;;; in the week.  They are the days the author's lectionary gives a Torah
;;; reading of their own -- yom tov and chol hamoed, kept as outside
;;; Israel; Chanukah; Purim; and the fasts.  Weekday Rosh Chodesh has no
;;; entry in the lectionary, and Yom HaShoah and Yom Ha-Atzmaut read the
;;; weekly seder, so none of those is here.

(defparameter *weekday-festival-occasions*
  '(("Rosh HaShana"            "Weekday Rosh Hashanah, first day")
    ("Rosh HaShana II"         "Rosh Hashanah, second day")
    ("Tzom Gedaliah"           "Fast of Gedaliah")
    ("Yom Kippur"              "Weekday Yom Kippur morning" "Yom Kippur afternoon")
    ("Sukkot"                  "Succoth, first day")
    ("Sukkot II"               "Succoth, second day")
    ("Chol HaMoed Sukkot I"    "First Intermediate Weekday of Succoth")
    ("Chol HaMoed Sukkot II"   "Second Intermediate Weekday of Succoth")
    ("Chol HaMoed Sukkot III"  "Third Intermediate Weekday of Succoth")
    ("Chol HaMoed Sukkot IV"   "Fourth Intermediate Weekday of Succoth")
    ("Hoshana Rabbah"          "Hoshana Raba")
    ("Shemini Atzeret"         "Weekday Shemini Atzeret")
    ("Simchat Torah"           "Simchat Torah Evening" "Simchat Torah Morning")
    ("Chanukah I"              "Chanukah First Day")
    ("Chanukah II"             "Chanukah Second Day")
    ("Chanukah III"            "Chanukah Third Day")
    ("Chanukah IV"             "Chanukah Fourth Day")
    ("Chanukah V"              "Chanukah Fifth Day")
    ("Chanukah VI, Rosh Chodesh Tevet" "Chanukah Sixth Day (also Rosh Chodesh Tevet)")
    ("Chanukah VII"            "Chanukah Seventh Day")
    ("Chanukah VII, Rosh Chodesh Tevet" "Chanukah Seventh Day 2nd Day Rosh Chodesh Tevet")
    ("Chanukah VIII"           "Chanukah Eighth Day")
    ("Asara B'Tevet"           "Other Fast Days")
    ("Ta'anit Esther"          "Other Fast Days")
    ("Purim"                   "Purim")
    ("Pesach"                  "Weekday Pesach, first day")
    ("Pesach II"               "Pesach, second day")
    ("Chol HaMoed Pesach I"    "Pesach 1st of the Intermediate Days")
    ("Chol HaMoed Pesach II"   "Pesach 2nd of the Intermediate Days")
    ("Chol HaMoed Pesach III"  "Pesach 3rd of the Intermediate Days")
    ("Chol HaMoed Pesach IV"   "Pesach 4th of the Intermediate Days")
    ("Pesach VII"              "Pesach, 7th day")
    ("Pesach VIII"             "Weekday Pesach, 8th day")
    ("Shavuot"                 "Shabuot, first day")
    ("Shavuot II"              "Weekday Shabuot, second day")
    ("Shiva Asar B'Tammuz"     "Fast of the 17th of Tammuz")
    ("Tisha B'Av"              "Tisha B’Ab evening" "Tisha B'Av, Morning" "Tisha B'Av afternoon"))
  "For each festival WEEKDAY-FESTIVAL can name, the lectionary occasions read
on it.  Chol hamoed takes the lectionary's intermediate day by the day of
the month, 17 Tishri or Nisan being the first.")

(defparameter *weekday-festival-days*
  '(((7 . 1) . "Rosh HaShana") ((7 . 2) . "Rosh HaShana II")
    ((7 . 10) . "Yom Kippur")
    ((7 . 15) . "Sukkot") ((7 . 16) . "Sukkot II")
    ((7 . 17) . "Chol HaMoed Sukkot I") ((7 . 18) . "Chol HaMoed Sukkot II")
    ((7 . 19) . "Chol HaMoed Sukkot III") ((7 . 20) . "Chol HaMoed Sukkot IV")
    ((7 . 21) . "Hoshana Rabbah") ((7 . 22) . "Shemini Atzeret")
    ((7 . 23) . "Simchat Torah")
    ((10 . 10) . "Asara B'Tevet")
    ((1 . 15) . "Pesach") ((1 . 16) . "Pesach II")
    ((1 . 17) . "Chol HaMoed Pesach I") ((1 . 18) . "Chol HaMoed Pesach II")
    ((1 . 19) . "Chol HaMoed Pesach III") ((1 . 20) . "Chol HaMoed Pesach IV")
    ((1 . 21) . "Pesach VII") ((1 . 22) . "Pesach VIII")
    ((3 . 6) . "Shavuot") ((3 . 7) . "Shavuot II"))
  "Festivals on a fixed (HEBREW-MONTH . DAY), as kept outside Israel.
Asara B'Tevet never falls on Shabbat, so it is never moved.")

(defun fast-day (absolute)
  "The fast kept on ABSOLUTE, or NIL.  A fast falling on Shabbat is kept on
Sunday, except Ta'anit Esther, which is brought forward to Thursday."
  (let ((year (hebrew-year-of absolute)))
    (flet ((kept (month day)
             (let ((date (absolute-from-hebrew (list month day year))))
               (if (saturday-p date) (1+ date) date))))
      (cond ((= absolute (kept 7 3)) "Tzom Gedaliah")
            ((= absolute (kept 4 17)) "Shiva Asar B'Tammuz")
            ((= absolute (kept 5 9)) "Tisha B'Av")
            ((= absolute (let ((date (absolute-from-hebrew (list (adar year) 13 year))))
                           (if (saturday-p date) (- date 2) date)))
             "Ta'anit Esther")))))

(defun chanukah-day (absolute)
  "The name of the day of Chanukah ABSOLUTE is, or NIL."
  (when (chanukah-p absolute)
    (let* ((k (1+ (- absolute (absolute-from-hebrew
                               (list 9 25 (hebrew-year-of absolute))))))
           (name (format nil "Chanukah ~@r" k)))
      (if (and (member k '(6 7)) (rosh-chodesh absolute))
          (format nil "~a, Rosh Chodesh Tevet" name)
          name))))

(defun weekday-festival (absolute)
  "The festival whose own Torah reading is read on the weekday ABSOLUTE, or
NIL.  NIL on Shabbat, whose festivals FESTIVAL-SHABBAT names."
  (unless (saturday-p absolute)
    (let ((hebrew (hebrew-from-absolute absolute)))
      (or (cdr (assoc (cons (extract-month hebrew) (extract-day hebrew))
                      *weekday-festival-days* :test #'equal))
          (chanukah-day absolute)
          (and (= 14 (extract-day hebrew))
               (= (adar (extract-year hebrew)) (extract-month hebrew))
               "Purim")
          (fast-day absolute)))))

(defun weekday-festival-lectionary (name)
  "The lectionary entries read on the weekday festival NAME, as plists."
  (loop for occasion in (rest (assoc name *weekday-festival-occasions* :test #'string=))
        append (remove occasion *festival-lectionary*
                       :key (lambda (e) (getf e :occasion)) :test-not #'string=)))

(defun weekday-festival-reading (name)
  "The Torah reading of the weekday festival NAME: the first of its
lectionary entries, other than an evening's, that reads one."
  (loop for entry in (weekday-festival-lectionary name)
        for torah = (getf entry :torah)
        when (and (digit-char-p (char torah (1- (length torah))))
                  (not (search "evening" (getf entry :occasion) :test #'char-equal)))
          return torah))

;;; Other names a Shabbat carries, as the chart prints under its date.

(defun rosh-chodesh-first-day-p (absolute)
  "True when ABSOLUTE begins a Rosh Chodesh other than Tishri's."
  (let* ((hebrew (hebrew-from-absolute absolute))
         (day (extract-day hebrew)))
    (and (or (= day 30)
             (and (= day 1)
                  (/= 30 (extract-day (hebrew-from-absolute (1- absolute))))))
         (/= 7 (extract-month (hebrew-from-absolute (+ absolute (if (= day 30) 1 0))))))))

(defun ordinal (k)
  "1st, 2nd, 3rd, 4th ..."
  (format nil "~d~a" k (case k (1 "st") (2 "nd") (3 "rd") (t "th"))))

(defun occasions-on (absolute)
  "Names the chart gives the Shabbat ABSOLUTE besides any festival:
Shabbat Shuvah, HaGadol, Chanukah, Mevarchim, Chazon, Nachamu, and the
Sabbaths of Penitence and Consolation."
  (let* ((year (hebrew-year-of absolute))
         (chazon (kday-on-or-before (absolute-from-hebrew (list 5 9 year)) 6))
         (names '()))
    (flet ((add (name) (push name names)))
      (when (= absolute (kday-on-or-before (absolute-from-hebrew (list 7 9 year)) 6))
        (add "Shabbat Shuvah"))
      (when (= absolute (kday-on-or-before (absolute-from-hebrew (list 1 14 year)) 6))
        (add "Shabbat HaGadol"))
      (when (chanukah-p absolute)
        (add "Shabbat Chanukah"))
      (when (= absolute chazon)
        (add "Shabbat Chazon"))
      (when (= absolute (+ chazon 7))
        (add "Shabbat Nachamu"))
      (loop for k from 1 to 3
            when (= absolute (+ chazon (* 7 (- k 3))))
              do (add (format nil "~a Sabbath of Penitence" (ordinal k))))
      (loop for k from 1 to 7
            when (= absolute (+ chazon (* 7 k)))
              do (add (format nil "~a Sabbath of Consolation" (ordinal k))))
      (when (loop for day from (1+ absolute) to (+ absolute 7)
                    thereis (rosh-chodesh-first-day-p day))
        (add "Shabbat Mevarchim")))
    (nreverse names)))
