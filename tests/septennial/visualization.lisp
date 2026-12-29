;;;; visualization.lisp --- Tests for septennial/visualization.

(defpackage #:septennial/visualization-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:test)
  (:import-from #:calendar
                #:absolute-from-hebrew)
  (:import-from #:septennial/visualization
                #:*overview-cycles*
                #:cycle-rounds
                #:format-overview-html
                #:format-timeline-html
                #:timeline-entries
                #:timeline-entry-absolute
                #:timeline-entry-cycle
                #:timeline-entry-festivals
                #:timeline-entry-round
                #:timeline-entry-sedarim
                #:weekday-entries))

(in-package #:septennial/visualization-tests)

(def-suite :septennial/visualization
  :description "The author's chart as a timeline.")

(in-suite :septennial/visualization)

(defun heb (month day year) (absolute-from-hebrew (list month day year)))

(defun entry-on (day)
  (find day (timeline-entries) :key #'timeline-entry-absolute))

(test every-shabbat-of-the-seven-years
  (let ((entries (timeline-entries)))
    (is (= (loop for day from (heb 7 1 5783) below (heb 7 1 5790)
                 count (= 6 (mod day 7)))
           (length entries)))
    (is (every (lambda (entry) (= 6 (mod (timeline-entry-absolute entry) 7))) entries))
    ;; Each Shabbat reads sedarim or a festival portion, never both or neither.
    (is (every (lambda (entry)
                 (not (eq (null (timeline-entry-sedarim entry))
                          (null (timeline-entry-festivals entry)))))
               entries))))

(test each-round-reads-every-seder-once-in-order
  (dolist (round '(1 2))
    (is (equal (loop for n from 1 to 175 collect n)
               (loop for entry in (timeline-entries)
                     when (= round (timeline-entry-round entry))
                       append (timeline-entry-sedarim entry))))))

(test festival-portions-all-have-readings
  (dolist (entry (timeline-entries))
    (loop for (name . reading) in (timeline-entry-festivals entry)
          do (is (stringp reading) "~a has no reading" name))))

(test entries-follow-the-authors-chart
  (is (equal '(19 20) (timeline-entry-sedarim (entry-on (heb 11 20 5783)))))
  (is (equal '(1) (timeline-entry-sedarim (entry-on (heb 1 3 5786)))))
  (is (= 2 (timeline-entry-round (entry-on (heb 1 3 5786)))))
  (is (= 1 (timeline-entry-round (entry-on (heb 12 4 5786)))))
  ;; The chart reads 88 and 89 where the rule would put Shabbat Shekalim.
  (is (equal '(88 89) (timeline-entry-sedarim (entry-on (heb 11 29 5788)))))
  (is (equal '(("Shabbat Zachor" . "Deuteronomy 24:19 - 25:19"))
             (timeline-entry-festivals (entry-on (heb 12 11 5786))))))

(defun all-entries (&optional (year 5783))
  "The Shabbatot and weekday festivals of the cycle, as a page shows them."
  (append (timeline-entries year) (weekday-entries year)))

(defun count-matches (string pattern)
  (loop for start = 0 then (+ found (length pattern))
        for found = (search pattern string :start2 start)
        while found
        count t))

(test cycle-layout
  (let ((html (with-output-to-string (out)
                (format-timeline-html :layout :cycle :stream out :links t)))
        (entries (all-entries)))
    (is (= (length entries) (count-matches html "<li class=\"entry ")))
    (is (= (length (weekday-entries)) (count-matches html "<li class=\"entry weekday\"")))
    (is (= 7 (count-matches html "<li class=\"year\"")))
    (is (= 2 (count-matches html "<li class=\"marker\">Round ")))
    (is (search "(shemittah)" html))
    (is (search "<a href=\"timeline-two-rounds.html\">Two rounds side by side</a>" html))
    (is (search "<a href=\"timeline-overview.html\">Overview of many cycles</a>" html))))

(test rounds-layout
  (let ((html (with-output-to-string (out)
                (format-timeline-html :layout :rounds :stream out)))
        (entries (all-entries)))
    (is (= (length entries) (count-matches html "<li class=\"entry ")))
    ;; Three and a half years is 42 months a side, leap Adars counted once.
    (is (= 42 (count-matches html "<section class=\"mrow\">")))
    (is (= 42 (count-matches html "<div class=\"cell r1\">")))
    (is (= 42 (count-matches html "<div class=\"cell r2\">")))
    ;; Every Shabbat that reads sedarim names them, for the script to join
    ;; each seder's two readings.
    (is (= (count-if #'timeline-entry-sedarim entries)
           (count-matches html " data-sedarim=\"")))
    (is (search "<svg id=\"links\"" html))
    (is (search "<script>" html))
    (is (search "Round 1<small>6 Tishri 5783 – 4 Adar 5786</small>" html))
    (is (search "Round 2<small>3 Nisan 5786 – 28 Elul 5789</small>" html))
    ;; Month 1 of each round: Tishri beside Nisan.
    (is (search "Tishri 5783</h3>" html))
    (is (search "Nisan 5786</h3>" html))))

(test cards-open-every-reading
  "Both layouts carry the readings dialog, the readings of all 175 sedarim
and of every festival shown, and a focusable card for every Shabbat."
  (dolist (layout '(:cycle :rounds))
    (let ((html (with-output-to-string (out)
                  (format-timeline-html :layout layout :stream out)))
          (entries (timeline-entries)))
      (is (= 1 (count-matches html "<dialog id=\"readings\"")))
      (is (search "<script type=\"application/json\" id=\"seder-readings\">" html))
      (is (= 175 (count-matches html "\"john\":")))
      (is (= (+ (length entries) (length (weekday-entries)))
             (count-matches html "role=\"button\" aria-haspopup=\"dialog\"")))
      (is (= (count-if #'timeline-entry-festivals entries)
             (count-matches html " data-festivals=\"")))
      (is (search "aria-label=\"All readings for Rosh Chodesh Adar and Shabbat Shekalim\"" html))
      (let* ((start (search "id=\"festival-readings\">" html))
             (json (subseq html start (search "</script>" html :start2 start))))
        (dolist (name (remove-duplicates
                       (loop for entry in entries
                             append (mapcar #'car (timeline-entry-festivals entry)))
                       :test #'string=))
          (is (search (format nil "\"~a\":[{" name) json) "~a missing" name))
        (is (search "Sephardim: I Samuel 15:1 - 15:34" json))
        (is (not (search "<" json :start2 20))))
      (is (search "aria-label=\"All readings for sedarim 43 and 44\"" html))
      ;; Readings are embedded as JSON, so nothing in them can close the
      ;; script element early.
      (let* ((start (search "id=\"seder-readings\">" html))
             (end (search "</script>" html :start2 start)))
        (is (not (search "<" html :start2 (+ start 20) :end2 end)))))))

;;; The overview.

(defun round-sedarim (round)
  (loop for (nil sedarim) in round append sedarim))

(test cycle-rounds-read-every-seder-in-order
  "Each round, of the author's cycle and of generated ones, reads 1..175."
  (dolist (year (list 5783 5790 5741 5860))
    (dolist (round (cycle-rounds year))
      (is (equal (loop for n from 1 to 175 collect n) (round-sedarim round))
          "cycle ~d" year))))

(test the-authors-cycle-is-the-chart
  "The overview's author's cycle agrees with the timeline, Shabbat for
Shabbat -- including 88 and 89 on 29 Shevat 5788, where the rebuilt chart
would have Shabbat Shekalim."
  (let ((overview (loop for round in (cycle-rounds 5783)
                        append (loop for (day sedarim) in round
                                     collect (cons day sedarim))))
        (timeline (loop for entry in (timeline-entries)
                        when (timeline-entry-sedarim entry)
                          collect (cons (timeline-entry-absolute entry)
                                        (timeline-entry-sedarim entry)))))
    (is (subsetp (remove-if-not #'cdr overview) timeline :test #'equal))
    (is (equal '(88 89) (cdr (assoc (heb 11 29 5788) overview))))))

(test overview-page
  (let ((html (with-output-to-string (out)
                (format-overview-html :stream out :links t))))
    (is (= (length *overview-cycles*) (count-matches html "{\"y\":")))
    (is (search "\"shown\":[5783,5790]" html))
    (is (= 1 (count-matches html "\"src\":\"author\"")))
    (is (search "<input id=\"zoom\" type=\"range\"" html))
    (is (search "<b>Overview of many cycles</b>" html))
    ;; The scroll indicators: faded edges around the stage, and the pager.
    (is (search "<div class=\"stage-wrap\"><main id=\"stage\">" html))
    (is (search "<span id=\"pager\" hidden>" html))
    (is (search "<a href=\"timeline-two-rounds.html\">" html))
    (let* ((start (search "id=\"overview-data\">" html))
           (end (search "</script>" html :start2 start)))
      (is (not (search "<" html :start2 (+ start 20) :end2 end))))))

(test overview-takes-any-cycles
  "Any list of years gives those cycles, each once, in order."
  (let ((html (with-output-to-string (out)
                (format-overview-html :stream out :years '(5800 5790 5791) :shown '(5790)))))
    (is (= 2 (count-matches html "{\"y\":")))
    (is (< (search "{\"y\":5790" html) (search "{\"y\":5797" html)))
    (is (search "\"shown\":[5790]" html))))

;;; Other cycles in the timelines.

(test timeline-of-a-generated-cycle
  "A cycle other than the author's comes from the chart builder, and still
reads every seder once, in order, in each round."
  (let ((entries (timeline-entries 5793)))
    (is (every (lambda (e) (= 5790 (timeline-entry-cycle e))) entries))
    (is (= (loop for day from (heb 7 1 5790) below (heb 7 1 5797)
                 count (= 6 (mod day 7)))
           (length entries)))
    (dolist (round '(1 2))
      (is (equal (loop for n from 1 to 175 collect n)
                 (loop for entry in entries
                       when (= round (timeline-entry-round entry))
                         append (timeline-entry-sedarim entry)))))
    (is (every (lambda (entry)
                 (not (eq (null (timeline-entry-sedarim entry))
                          (null (timeline-entry-festivals entry)))))
               entries))))

(test pages-per-cycle
  (is (equal "timeline-two-rounds.html" (septennial/visualization/page:timeline-file :rounds 5783)))
  (is (equal "timeline-two-rounds-5790.html" (septennial/visualization/page:timeline-file :rounds 5790)))
  (is (equal "timeline-seven-years-5790.html" (septennial/visualization/page:timeline-file :cycle 5790)))
  (is (equal "timeline-overview.html" (septennial/visualization/page:timeline-file :overview 5790)))
  (let ((html (with-output-to-string (out)
                (format-timeline-html :layout :cycle :year 5790 :stream out :links t
                                      :cycles '(5783 5790 5797)))))
    (is (search "<h1>Septennial Torah cycle 5790–5796</h1>" html))
    (is (search "as the chart builder lays it out" html))
    (is (search "<li class=\"year\" id=\"y5796\"><h2>5796<small>Year 7 (shemittah)" html))
    ;; The other layout of the same cycle, and a menu of the cycles written.
    (is (search "<a href=\"timeline-two-rounds-5790.html\">Two rounds side by side</a>" html))
    (is (search "<option value=\"timeline-seven-years-5790.html\" selected>5790–5796</option>" html))
    ;; Text is escaped, the apostrophe included.
    (is (search "<option value=\"timeline-seven-years.html\">5783–5789 (author&#x27;s chart)</option>" html))
    (is (= 3 (count-matches html "<option ")))))

(test overview-links-each-cycle
  (let ((html (with-output-to-string (out)
                (format-overview-html :stream out :years '(5783 5790) :links t))))
    (is (search "\"page\":\"timeline-two-rounds.html\"" html))
    (is (search "\"page\":\"timeline-two-rounds-5790.html\"" html)))
  (let ((html (with-output-to-string (out)
                (format-overview-html :stream out :years '(5783)))))
    (is (search "\"page\":\"\"" html))))

;;; Weekday festivals.

(test weekday-festivals-of-the-cycle
  "Every weekday festival falls on a weekday, reads something of its own,
and has its lectionary entries on the page."
  (let ((entries (weekday-entries)))
    (is (every (lambda (e) (/= 6 (mod (timeline-entry-absolute e) 7))) entries))
    (is (every (lambda (e) (null (timeline-entry-sedarim e))) entries))
    (loop for e in entries
          for (name . reading) = (first (timeline-entry-festivals e))
          do (is (stringp reading) "~a has no reading" name))
    (flet ((on (month day year)
             (car (first (timeline-entry-festivals (find (heb month day year) entries
                                                         :key #'timeline-entry-absolute))))))
      (is (equal "Rosh HaShana" (on 7 1 5783)))
      (is (equal "Tzom Gedaliah" (on 7 3 5783)))
      (is (equal "Purim" (on 12 14 5783)))
      ;; 5784 is a leap year: Purim is in Adar II.
      (is (equal "Purim" (on 13 14 5784)))
      (is (equal "Chanukah VII, Rosh Chodesh Tevet" (on 10 1 5783)))
      ;; 9 Av 5789 is Shabbat, so the fast is kept on Sunday.
      (is (= 6 (mod (heb 5 9 5789) 7)))
      (is (null (find (heb 5 9 5789) entries :key #'timeline-entry-absolute)))
      (is (equal "Tisha B'Av" (on 5 10 5789))))))

(test weekday-festival-cards
  (let ((html (with-output-to-string (out)
                (format-timeline-html :layout :cycle :stream out))))
    (is (search "<span class=\"key weekday\">" html))
    (is (search "data-weekday=\"Purim\" data-date=\"Tuesday, 14 Adar 5783" html))
    (let* ((start (search "id=\"weekday-readings\">" html))
           (json (subseq html start (search "</script>" html :start2 start))))
      (is (search "\"Tisha B'Av\":[{\"occasion\":\"Tisha B’Ab evening\"" json)))
    (is (search "<input type=\"checkbox\" id=\"show-weekdays\" checked>" html))
    (is (search "body.no-weekdays .entry.weekday { display: none; }" html))
    ;; A weekday festival is not counted among the festival Shabbatot.
    (is (not (search "data-festivals=\"Purim\"" html)))))

;;; The calendar.

(test calendar-layout
  "A grid for every Hebrew month of the cycle, a cell for every day, and
every day with a reading opening the dialog."
  (let ((html (with-output-to-string (out)
                (format-timeline-html :layout :calendar :stream out :links t
                                      :cycles '(5783 5790)))))
    (is (= (loop for year from 5783 to 5789
                 sum (calendar:last-month-of-hebrew-year year))
           (count-matches html "<section class=\"cal-month\">")))
    (is (= (- (heb 7 1 5790) (heb 7 1 5783)) (count-matches html "<div class=\"day")))
    (is (= (length (all-entries))
           (count-matches html "role=\"button\" aria-haspopup=\"dialog\"")))
    (is (= 7 (count-matches html "<h2 class=\"cal-year\"")))
    (is (search "<h3>Tishri 5783<small>Sep – Oct 2022</small><small class=\"round\">Round 1</small></h3>" html))
    (is (search "<h3>Nisan 5786<small>Mar – Apr 2026</small><small class=\"round\">Round 2</small></h3>" html))
    ;; 1 Tishri 5783 was a Monday, the second column.
    (is (search (format nil "<div class=\"day weekday\" id=\"d~d\" style=\"grid-column: 2\""
                        (heb 7 1 5783))
                html))
    ;; Shabbat 6 Tishri 5783: seder 1, with the Gregorian date under the Hebrew.
    (is (search "<div class=\"dates\"><span class=\"hd\">6</span><span class=\"gd\">1 Oct</span></div><div class=\"reading\"><div><span class=\"num\">1</span> <span class=\"ref\">Genesis 2:4 - 3:21</span></div>" html))
    (is (search "data-weekday=\"Purim\"" html))
    ;; Each cell dates itself for the dialog, whatever it reads.
    (is (search "data-sedarim=\"19 20\" data-date=\"20 Shevat 5783 · 11 Feb 2023\"" html))
    (is (search "data-festivals=\"Chol HaMoed Sukkot\" data-date=\"20 Tishri 5783 · 15 Oct 2022\"" html))
    (is (search "data-weekday=\"Purim\" data-date=\"Tuesday, 14 Adar 5783 · 7 Mar 2023\"" html))
    (is (not (search "NIL" html)))
    (is (search "<b>Calendar</b>" html))
    (is (search "<option value=\"timeline-calendar-5790.html\">" html))
    (is (search "<dialog id=\"readings\"" html))))

(test calendar-pages
  (is (equal "timeline-calendar.html" (septennial/visualization/page:timeline-file :calendar 5783)))
  (is (equal "timeline-calendar-5790.html" (septennial/visualization/page:timeline-file :calendar 5790))))

;;; The calendar overview.

(test calendar-overview-page
  (let ((html (with-output-to-string (out)
                (septennial/visualization:format-calendar-overview-html :stream out :years '(5783 5790 5797)
                                                        :links t))))
    (is (= 3 (count-matches html "\"src\":")))
    (is (= 21 (count-matches html "\"label\":")))
    (is (search "\"shown\":[5783,5790]" html))
    (is (search "\"page\":\"timeline-calendar.html\"" html))
    (is (search "\"page\":\"timeline-calendar-5790.html\"" html))
    ;; 5784 is a leap year: thirteen months, Adar I and Adar II in slots 5 and 6.
    (is (search (format nil "{\"y\":5784,\"label\":\"Year 2 · 2023–24\",\"m\":[[0,\"Tishri\",~d,30]"
                        (heb 7 1 5784))
                html))
    (is (search (format nil "[6,\"Adar II\",~d,29]" (heb 13 1 5784)) html))
    ;; Days with readings: a seder pair, a festival Shabbat and a weekday festival.
    (is (search (format nil "[~d,1,\"19 20\",\"20 Shevat 5783 · 11 Feb 2023\"]" (heb 11 20 5783)) html))
    (is (search (format nil "[~d,2,\"Chol HaMoed Sukkot\"," (heb 7 20 5783)) html))
    (is (search (format nil "[~d,3,\"Purim\"" (heb 12 14 5783)) html))
    (is (search "<b>Calendars of many cycles</b>" html))
    (is (search "data-by=\"year\"" html))
    (is (search "id=\"show-weekdays\"" html))
    (let* ((start (search "id=\"calendar-overview-data\">" html))
           (end (search "</script>" html :start2 start)))
      (is (not (search "<" html :start2 (+ start 30) :end2 end))))))

(test calendar-overview-in-the-views
  (is (equal "timeline-calendar-overview.html"
             (septennial/visualization/page:timeline-file :calendar-overview 5790)))
  (let ((html (with-output-to-string (out)
                (format-timeline-html :layout :calendar :year 5790 :stream out :links t
                                      :cycles '(5783 5790)))))
    (is (search "<a href=\"timeline-calendar-overview.html\">Calendars of many cycles</a>" html))
    ;; Every day of the calendar can be linked to.
    (is (search (format nil "id=\"d~d\"" (heb 8 2 5790)) html))))
