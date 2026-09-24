;;;; chart.lisp --- The reading chart, laid out as the author's.
;;;;
;;;; A row per seder, with the date it is read on in each round side by
;;;; side; seder 175 opens the table with the Bereshit that precedes each
;;;; round, and closes it followed by seder 1 of the round after.  Festival
;;;; Shabbatot sit between the sedarim they fall between, and two sedarim
;;;; read together share one date cell.
;;;;
;;;; Unlike the original, a festival row carries one round's festival only,
;;;; so its name is never set beside another round's reading.

(in-package #:shemittah/visualization)

(defun lines (&rest parts)
  "PARTS, one to a line: each but the last followed by a <br>."
  (loop for (part . more) on (remove nil parts)
        collect part
        when more collect (</> (br))))

(defun date-label (slot)
  (let ((hebrew (chart-slot-hebrew-date slot)))
    (format nil "~a ~d, ~d"
            (hebrew-month-name (extract-month hebrew) (extract-year hebrew))
            (extract-day hebrew)
            (extract-year hebrew))))

(defun date-cell (slot span)
  "The date cell for SLOT, spanning SPAN rows; none where an earlier cell
spans this row."
  (cond ((eq span :covered) nil)
        ((null span) (</> (td :class "date")))
        (t (</> (td :class "date" :rowspan (and (> span 1) (princ-to-string span))
                  (apply #'lines (date-label slot)
                         (append (chart-slot-festival slot) (chart-slot-occasions slot))))))))

(defun seder-cell (n)
  (let ((seder (shemittah-seder n)))
    (</> (td (b (format nil "~3,'0d – ~a" n (or (getf seder :verses) "")))
             (br)
             (span :class "he" :dir "rtl" :lang "he" (or (getf seder :title) ""))))))

(defun summary-cell (text)
  "The summary's sections, one to a line."
  (</> (td (apply #'lines
                  (mapcar (lambda (part) (string-trim " " part))
                          (remove "" (uiop:split-string (or text "") :separator '(#\·))
                                  :test #'string= :key (lambda (s) (string-trim " " s))))))))

(defparameter *text-columns*
  '((:psalms "Psalms")
    (:prophets "Prophets")
    (:peshat "Peshat" "Mishnah of Mark, 1–2 Peter, & Jude")
    (:luke "Tosefta of Luke")
    (:remes "Remes/Gemara of Acts/Romans and James")
    (:matthew "Matthew")
    (:john "John"))
  "Columns after the dates: the seder table key and its heading, a line to
a string.")

(defun chart-rows (chart)
  "The table's rows, as (:seder N SLOT-1 SLOT-2) or (:festival NIL SLOT-1
SLOT-2) with one of the two slots NIL."
  (destructuring-bind (round-1 round-2) (chart-rounds chart)
    (let* ((slots-1 (chart-round-slots round-1))
           (slots-2 (chart-round-slots round-2))
           (end-1 (find 175 slots-1 :key #'chart-slot-sedarim :test #'member))
           (end-2 (find 175 slots-2 :key #'chart-slot-sedarim :test #'member))
           (rows '()))
      (labels ((row (kind n a b) (push (list kind n a b) rows))
               (festivals (slots column)
                 (dolist (slot slots)
                   (when (chart-slot-festival slot)
                     (if (= column 1)
                         (row :festival nil slot nil)
                         (row :festival nil nil slot)))))
               (after (slots n)
                 "Slots after the one reading N, up to the next with a seder.
None when N is read together with a later seder: those come after it."
                 (let ((tail (member n slots :key #'chart-slot-sedarim :test #'member)))
                   (when (= n (car (last (chart-slot-sedarim (first tail)))))
                     (loop for slot in (rest tail)
                           until (chart-slot-sedarim slot)
                           collect slot))))
               (reading (slots n)
                 (find n slots :key #'chart-slot-sedarim :test #'member)))
        ;; Bereshit before each round, and what separates it from seder 1.
        (let ((previous (first (chart-opening chart))))
          (row :seder 175 previous end-1)
          (festivals (rest (chart-opening chart)) 1)
          (festivals (after slots-1 175) 2))
        (loop for n from 1 to 174
              do (row :seder n (reading slots-1 n) (reading slots-2 n))
                 (festivals (after slots-1 n) 1)
                 (festivals (after slots-2 n) 2))
        ;; Bereshit at the end of each round, then the round that follows.
        (row :seder 175 end-1 end-2)
        (festivals (after slots-1 175) 1)
        (festivals (after slots-2 175) 2)
        (row :seder 1 (first slots-2) (chart-next-start chart)))
      (nreverse rows))))

(defun date-spans (rows column)
  "Vector of rowspans for COLUMN (2 or 3 in a row): a count to open a cell,
:COVERED where an earlier cell spans, NIL for an empty cell.  Consecutive
rows showing the same Shabbat -- sedarim read together -- share one cell."
  (let* ((rows (coerce rows 'vector))
         (n (length rows))
         (spans (make-array n :initial-element nil)))
    (dotimes (i n spans)
      (let ((slot (nth column (aref rows i))))
        (when (and slot (null (aref spans i)))
          (let ((last i))
            (loop for j from (1+ i) below n
                  for other = (nth column (aref rows j))
                  do (cond ((eq other slot) (setf last j))
                           ((null other))
                           (t (return))))
            (setf (aref spans i) (1+ (- last i)))
            (loop for j from (1+ i) to last
                  do (setf (aref spans j) :covered))))))))

(defun chart-row (row spans-1 spans-2 i)
  (destructuring-bind (kind n slot-1 slot-2) row
    (ecase kind
      (:seder
       (let ((seder (shemittah-seder n)))
         (</> (tr (seder-cell n)
                  (date-cell slot-1 (aref spans-1 i))
                  (summary-cell (getf seder :summary))
                  (date-cell slot-2 (aref spans-2 i))
                  (loop for (key) in *text-columns*
                        collect (</> (td (or (getf seder key) ""))))))))
      (:festival
       (let ((slot (or slot-1 slot-2)))
         (</> (tr :class "festival"
                (td (apply #'lines
                           (loop for name in (chart-slot-festival slot)
                                 for reading = (festival-reading name)
                                 collect (</> (b name))
                                 when reading collect reading)))
                (date-cell slot-1 (aref spans-1 i))
                (td)
                (date-cell slot-2 (aref spans-2 i))
                (loop repeat (length *text-columns*) collect (</> (td))))))))))

(defun format-chart-html (chart &optional (stream *standard-output*))
  "Write CHART to STREAM as an HTML page laid out like the author's chart."
  (let* ((rows (chart-rows chart))
         (spans-1 (date-spans rows 2))
         (spans-2 (date-spans rows 3))
         (start (chart-start-year chart)))
    (write-html
     (</> (ac-page :title (format nil "Table of 175 Torah Sedarim, ~a" (cycle-name start))
                   :css *chart-css*
            (h1 "Bet Din Bet El Table of 175 Torah Sedarim")
            (p :class "note"
              (format nil "Septennial cycle ~a.  ~:[Generated from the ~a chart by the author's rules, with festival portions from the author's festival lectionary.~;The author's chart for this cycle, rebuilt from its rules.~]"
                      (cycle-name start) (= start *reference-cycle*)
                      (cycle-name *reference-cycle*)))
            (table
              (thead
                (tr (th "Seder")
                    (th "Date 1st 3½ Year Cycle")
                    (th "Summary")
                    (th "Date 2nd 3½ Year Cycle")
                    (loop for (nil . heading) in *text-columns*
                          collect (</> (th (apply #'lines heading))))))
              (tbody
                (loop for row in rows
                      for i from 0
                      collect (chart-row row spans-1 spans-2 i))))))
     stream)
    chart))

(defun write-chart-html (chart pathname)
  "Write CHART to PATHNAME as HTML, and return PATHNAME."
  (with-open-file (out pathname :direction :output :if-exists :supersede
                                :external-format :utf-8)
    (format-chart-html chart out))
  pathname)
