;;;; readings.lisp --- Tests for the 3½-year Torah cycle.

(defpackage #:septennial/readings-tests
  (:use #:cl)
  (:import-from #:fiveam
                #:def-suite
                #:in-suite
                #:is
                #:test)
  (:import-from #:calendar
                #:absolute-from-hebrew)
  (:import-from #:septennial
                #:shemittah-reading
                #:shemittah-readings
                #:shemittah-seder
                #:torah-reading-cycle
                #:torah-reading-john
                #:torah-reading-kind
                #:torah-reading-occasion
                #:torah-reading-peshat
                #:torah-reading-seder
                #:torah-reading-verses))

(in-package #:septennial/readings-tests)

(def-suite :septennial/readings
  :description "Shemittah-cycle Torah readings.")

(in-suite :septennial/readings)

(test seder-catalog
  (let ((bereshit (shemittah-seder 175))
        (toldot (shemittah-seder 1)))
    (is (equal "Genesis 1:1 - 2:3" (getf bereshit :verses)))
    (is (search "בְּרֵאשִׁית" (getf bereshit :title)))
    (is (equal "Genesis 2:4 - 3:21" (getf toldot :verses)))))

(test first-shabbat-of-cycle
  "28 Elul 5782 / 24 September 2022 is seder 175, Bereshit."
  (let ((r (shemittah-reading '(6 28 5782))))
    (is (eq :seder (torah-reading-kind r)))
    (is (= 175 (torah-reading-seder r)))
    (is (equal "Genesis 1:1 - 2:3" (torah-reading-verses r)))
    (is (= 1 (torah-reading-cycle r))))
  (let ((r (shemittah-reading '(9 24 2022))))
    (is (= 175 (torah-reading-seder r)))))

(test shabbat-shuvah-5783
  "6 Tishri 5783 is seder 1, Shabbat Shuvah."
  (let ((r (shemittah-reading '(7 6 5783))))
    (is (= 1 (torah-reading-seder r)))
    (is (search "Shabbat Shuvah" (torah-reading-occasion r)))
    (is (equal "Genesis 2:4 - 3:21" (torah-reading-verses r)))))

(test next-seder
  "13 Tishri 5783 is seder 2."
  (let ((r (shemittah-reading '(7 13 5783))))
    (is (= 2 (torah-reading-seder r)))
    (is (equal "Genesis 3:22 - 4:26" (torah-reading-verses r)))))

(test weekday-uses-coming-shabbat
  "A Wednesday in that week still yields seder 1."
  (let ((r (shemittah-reading '(7 3 5783))))
    (is (= 1 (torah-reading-seder r)))))

(test second-cycle-opens-with-bereshit
  "4 Adar 5786 restarts at seder 175."
  (let ((r (shemittah-reading '(12 4 5786))))
    (is (= 175 (torah-reading-seder r)))
    (is (= 2 (torah-reading-cycle r)))))

(test shabbat-hagadol-is-weekly-seder
  "10 Nisan 5786 is seder 2, labeled Shabbat HaGadol."
  (let ((r (shemittah-reading '(1 10 5786))))
    (is (eq :seder (torah-reading-kind r)))
    (is (= 2 (torah-reading-seder r)))
    (is (search "Hagadol" (torah-reading-occasion r) :test #'char-equal))))

(test special-shabbat-overrides-seder
  "11 Adar 5786 is Shabbat Zachor, not a numbered seder."
  (let ((r (shemittah-reading '(12 11 5786))))
    (is (eq :festival (torah-reading-kind r)))
    (is (null (torah-reading-seder r)))
    (is (search "Zachor" (torah-reading-occasion r)))))

(test gregorian-lookup
  (is (= 1 (torah-reading-seder (shemittah-reading '(10 1 2022))))))

(test scripture-names-are-spelled-out
  (let ((bereshit (shemittah-seder 175))
        (shemot (shemittah-seder 48))
        (asterisk (shemittah-seder 64))
        (minhag (shemittah-seder 35)))
    (is (equal "Genesis 1:1 - 2:3" (getf bereshit :verses)))
    (is (equal "Exodus 1:1 - 1:22" (getf shemot :verses)))
    (is (equal "Isaiah 61:6 - 62:4 *Isaiah 49:14 - 51:3"
               (getf asterisk :prophets)))
    (is (equal "Sephardim: I Kings 7:13 - 7:26 Ashkenazim: I Kings 7:40 - 7:50"
               (getf minhag :prophets)))))

(test paired-readings
  "Extra columns: peshat (Mark/Peter/Jude), Luke, remes, Matthew, John."
  (let ((bereshit (shemittah-seder 175))
        (r (shemittah-reading '(6 28 5782))))
    (is (equal "Mark 1:1 - 1:2" (getf bereshit :peshat)))
    (is (equal "Luke 1:1 - 2:50" (getf bereshit :luke)))
    (is (equal "Acts 1:1 - 1:4" (getf bereshit :remes)))
    (is (equal "Matthew 28:16 - 28:20" (getf bereshit :matthew)))
    (is (equal "John 1:1 - 1:5" (getf bereshit :john)))
    (is (equal "Mark 1:1 - 1:2" (torah-reading-peshat r)))
    (is (equal "John 1:1 - 1:5" (torah-reading-john r)))
    ;; Accessors also accept the list from SHEMITTAH-READINGS.
    (is (equal "Mark 1:1 - 1:2"
               (torah-reading-peshat (shemittah-readings '(6 28 5782)))))))

;;; The chart shows two readings read on one Shabbat as a single date cell
;;; spanning both rows.  The CSV export lost those merged cells, so these
;;; guard the import from data/bimodal.html.

(defun sedarim-on (date)
  (remove nil (mapcar #'torah-reading-seder (shemittah-readings date))))

(test combined-readings-share-a-shabbat
  (is (equal '(19 20) (sedarim-on '(11 20 5783))))
  (is (equal '(22 23) (sedarim-on '(1 3 5783))))
  (is (equal '(127 128) (sedarim-on '(4 9 5785))))
  (is (equal '(10 11) (sedarim-on '(3 21 5786)))))

(test combined-readings-are-all-returned
  (flet ((sedarim (date)
           (mapcar #'torah-reading-seder (shemittah-reading date))))
    (is (equal '(19 20) (sedarim '(11 20 5783))))
    (is (equal '(1) (sedarim '(7 6 5783))))
    ;; A weekday yields the coming Shabbat's pair.
    (is (equal '(19 20) (sedarim '(11 16 5783))))
    ;; Listed under both rounds at the seam, but read once.
    (is (equal '(175) (sedarim '(12 4 5786))))
    (is (equal '(1) (sedarim '(1 3 5786))))
    ;; A festival replaces the seder and is read alone.
    (let ((zachor (shemittah-reading '(12 11 5786))))
      (is (= 1 (length zachor)))
      (is (eq :festival (torah-reading-kind (first zachor)))))
    (is (null (shemittah-reading '(1 1 2040))))))

(test shabbat-chanukah-keeps-its-reading
  (is (equal '(57) (sedarim-on '(9 26 5784))))
  (is (equal '(102) (sedarim-on '(9 27 5785)))))

(test every-reading-is-read-in-each-round
  "Each round of the chart reads all 175 sedarim on a Shabbat."
  (let ((rounds (list (list 1) (list 2))))
    (loop for day from (absolute-from-hebrew '(6 28 5782))
            to (absolute-from-hebrew '(7 6 5790)) by 7
          do (dolist (r (shemittah-readings day))
               (let ((n (torah-reading-seder r)))
                 (when n
                   (pushnew n (cdr (assoc (torah-reading-cycle r) rounds)))))))
    (dolist (round rounds)
      (is (= 175 (length (cdr round)))
          "round ~d reads ~d of 175 sedarim" (car round) (length (cdr round))))))
