;;;; readings.lisp --- Torah readings for the 3½-year shemittah cycle.
;;;;
;;;; The Bet Din Bet El table divides the Torah into 175 sedarim read
;;;; sequentially on ordinary Shabbatot, finishing once every 3½ years
;;;; (twice per seven-year shemittah).  Festival and special-Shabbat
;;;; leinings interrupt that sequence.
;;;;
;;;; The dated table, generated into its own package in readings-data.lisp,
;;;; covers 28 Elul 5782 through 6 Tishri 5790.  Lookup is by the Saturday
;;;; on or after the given date.

(uiop:define-package #:septennial/readings
  (:use #:cl)
  (:import-from #:calendar/utils
                #:extract-day
                #:extract-month
                #:extract-year
                #:kday-on-or-before)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian)
  (:import-from #:septennial/readings-data
                #:*shemittah-occurrences*
                #:*shemittah-seder-table*)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:hebrew-leap-year
                #:last-day-of-hebrew-month)
  (:export #:torah-reading
           #:torah-reading-p
           #:torah-reading-kind
           #:torah-reading-cycle
           #:torah-reading-date
           #:torah-reading-seder
           #:torah-reading-verses
           #:torah-reading-title
           #:torah-reading-occasion
           #:torah-reading-torah
           #:torah-reading-psalms
           #:torah-reading-prophets
           #:torah-reading-peshat
           #:torah-reading-luke
           #:torah-reading-remes
           #:torah-reading-matthew
           #:torah-reading-john
           #:shemittah-seder
           #:shemittah-reading
           #:shemittah-readings
           #:shemittah-shabbat
           #:*shemittah-seder-table*))

(in-package #:septennial/readings)

(defstruct (torah-reading (:conc-name %torah-reading-))
  "One leining on a dated day of the shemittah cycle."
  kind                                  ; :seder, :festival or :note
  cycle                                 ; 1 = first 3½ years, 2 = second
  date                                  ; Hebrew (month day year)
  seder                                 ; 1..175, or NIL
  verses                                ; e.g. "Genesis 1:1 - 2:3"
  title                                 ; Hebrew incipit
  occasion                              ; "Shabbat Shuvah", "Rosh HaShana", ...
  torah                                 ; festival text when KIND is not :seder
  psalms
  prophets
  peshat                                 ; Mark / 1–2 Peter / Jude
  luke
  remes                                  ; Acts / Romans / James
  matthew
  john)

(defun leining (readings)
  "The entries of READINGS, one Shabbat's table entries, that are read.
A festival leining replaces the weekly seder and is read alone.  Otherwise
every seder is read -- two when the chart combines them -- each once, since
a seder at the seam between rounds is listed under both.  Failing both, the
first entry."
  (let ((festival (find :festival readings :key #'%torah-reading-kind)))
    (cond (festival (list festival))
          ((find :seder readings :key #'%torah-reading-kind)
           (remove-duplicates
            (remove :seder readings :key #'%torah-reading-kind :test-not #'eq)
            :key #'%torah-reading-seder :from-end t))
          (readings (list (first readings))))))

(defun primary-reading (readings)
  "The first reading of READINGS' leining."
  (first (leining readings)))

(defun coerce-torah-reading (x)
  "Accept a TORAH-READING or a list of them (as from SHEMITTAH-READINGS)."
  (cond ((torah-reading-p x) x)
        ((null x) nil)
        ((and (consp x) (torah-reading-p (car x)))
         (primary-reading x))
        (t (error 'type-error :datum x :expected-type 'torah-reading))))

(macrolet ((def-reading-accessor (name)
             (let ((internal (intern (format nil "%TORAH-READING-~A" name)))
                   (external (intern (format nil "TORAH-READING-~A" name))))
               `(defun ,external (reading)
                  (,internal (coerce-torah-reading reading))))))
  (def-reading-accessor kind)
  (def-reading-accessor cycle)
  (def-reading-accessor date)
  (def-reading-accessor seder)
  (def-reading-accessor verses)
  (def-reading-accessor title)
  (def-reading-accessor occasion)
  (def-reading-accessor torah)
  (def-reading-accessor psalms)
  (def-reading-accessor prophets)
  (def-reading-accessor peshat)
  (def-reading-accessor luke)
  (def-reading-accessor remes)
  (def-reading-accessor matthew)
  (def-reading-accessor john))

(defmethod print-object ((reading torah-reading) stream)
  (print-unreadable-object (reading stream :type t)
    (format stream "~a ~a~@[ ~a~]~@[ ~a~]"
            (%torah-reading-date reading)
            (%torah-reading-kind reading)
            (and (%torah-reading-seder reading)
                 (format nil "seder ~d" (%torah-reading-seder reading)))
            (or (%torah-reading-verses reading)
                (%torah-reading-occasion reading)))))

(defvar *shemittah-index* (make-hash-table :test #'eql)
  "Absolute date → list of TORAH-READING.")

(defun shemittah-seder (number)
  "Plist for seder NUMBER (1..175)."
  (aref *shemittah-seder-table* number))

(defun hebrew-date-valid-p (date)
  (let ((month (extract-month date))
        (day (extract-day date))
        (year (extract-year date)))
    (and (<= 1 month 13)
         (or (/= month 13) (hebrew-leap-year year))
         (<= 1 day (last-day-of-hebrew-month month year)))))

(defun occurrence-reading (plist)
  (let* ((kind (getf plist :kind))
         (seder-n (getf plist :seder))
         (seder (and seder-n (shemittah-seder seder-n))))
    (make-torah-reading
     :kind kind
     :cycle (getf plist :cycle)
     :date (getf plist :date)
     :seder seder-n
     :verses (or (getf seder :verses) (getf plist :verses))
     :title (getf seder :title)
     :occasion (getf plist :occasion)
     :torah (getf plist :torah)
     :psalms (or (getf seder :psalms) (getf plist :psalms))
     :prophets (or (getf seder :prophets) (getf plist :prophets))
     :peshat (or (getf seder :peshat) (getf plist :peshat))
     :luke (or (getf seder :luke) (getf plist :luke))
     :remes (or (getf seder :remes) (getf plist :remes))
     :matthew (or (getf seder :matthew) (getf plist :matthew))
     :john (or (getf seder :john) (getf plist :john)))))

(defun rebuild-shemittah-index ()
  "Rebuild *SHEMITTAH-INDEX* from *SHEMITTAH-OCCURRENCES*."
  (clrhash *shemittah-index*)
  (dolist (plist *shemittah-occurrences*)
    (let ((date (getf plist :date)))
      (when (hebrew-date-valid-p date)
        (let ((absolute (absolute-from-hebrew date))
              (reading (occurrence-reading plist)))
          (push reading (gethash absolute *shemittah-index*))))))
  (maphash (lambda (k v)
             (setf (gethash k *shemittah-index*) (nreverse v)))
           *shemittah-index*)
  *shemittah-index*)

(rebuild-shemittah-index)

(defun guess-calendar (date)
  "Hebrew if the year is 4000 or later, otherwise Gregorian."
  (if (>= (extract-year date) 4000)
      :hebrew
      :gregorian))

(defun coerce-absolute (date calendar)
  (etypecase date
    (integer date)
    (cons (ecase (if (eq calendar :auto) (guess-calendar date) calendar)
            (:hebrew (absolute-from-hebrew date))
            (:gregorian (absolute-from-gregorian date))))))

(defun shemittah-shabbat (date &optional (calendar :auto))
  "Absolute date of the Saturday on or after DATE."
  (kday-on-or-before (+ (coerce-absolute date calendar) 6) 6))

(defun readings-on (absolute)
  (copy-list (gethash absolute *shemittah-index*)))

(defun shemittah-readings (date &key (calendar :auto))
  "All table entries for the Shabbat on or after DATE.
DATE is a Hebrew (month day year) list, a Gregorian list, or an
absolute day number.  Years 4000 and later count as Hebrew when
CALENDAR is :AUTO."
  (readings-on (shemittah-shabbat date calendar)))

(defun shemittah-reading (date &key (calendar :auto))
  "Torah readings for the Shabbat on or after DATE, as a list of TORAH-READING.

A festival or special-Shabbat leining, when present, replaces the weekly
seder and is the only element.  Otherwise the list holds the seder read
that Shabbat, or both sedarim when the chart combines two.  NIL if the
Shabbat is outside the dated table (28 Elul 5782 – 6 Tishri 5790).

DATE may also be a TORAH-READING or a list of them, as from
SHEMITTAH-READINGS, in which case the ones that are read are returned.
The TORAH-READING-* accessors accept the list and read its first element."
  (cond ((torah-reading-p date) (list date))
        ((and (consp date) (torah-reading-p (car date))) (leining date))
        (t (leining (shemittah-readings date :calendar calendar)))))

#+nil
(let ((r (shemittah-reading '(1 6 5783))))
  (list (torah-reading-verses r)
        (torah-reading-luke r)))
                                        ; => ("Genesis 26:12 - 26:35" "Luke 6:10 - 6:11")

#+nil
(let ((r (shemittah-reading (calendar/gregorian::gregorian-from-absolute (absolute-from-hebrew '(1 6 5783))))))
  (list (torah-reading-verses r)
        (torah-reading-luke r)))
                                        ; => ("Genesis 26:12 - 26:35" "Luke 6:10 - 6:11")

