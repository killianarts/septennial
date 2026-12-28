(defpackage #:almighty-toki/calendar
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:ensure-toki)
  (:import-from #:almighty-toki/local-time
                #:timestamp-day-of-week
                #:days-in-month
                #:encode-timestamp
                #:+month-names+
                #:+utc-zone+)
  (:export #:*first-weekday*
           #:monthrange
           #:month-calendar
           #:year-calendar
           #:weekday-names
           #:format-month
           #:format-year
           #:print-month
           #:print-year
           #:format-week-header
           #:format-month-html
           #:format-year-html
           #:iter-month-days
           #:iter-month-dates))

(in-package #:almighty-toki/calendar)

(defvar *first-weekday* :monday
  "First day of the week. Default is :monday (ISO convention).")

(defvar +weekday-keywords+
  '(:monday :tuesday :wednesday :thursday :friday :saturday :sunday))

(defvar +short-day-names-2+
  '("Mo" "Tu" "We" "Th" "Fr" "Sa" "Su"))

(defvar +short-day-names-3+
  '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))

(defvar +long-day-names+
  '("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))

(defvar +css-day-classes+
  '("mon" "tue" "wed" "thu" "fri" "sat" "sun"))

(defun resolve-weekday-offset (firstweekday)
  "Return the ISO index (0=Monday, 6=Sunday) of FIRSTWEEKDAY, or signal an error."
  (or (position firstweekday +weekday-keywords+)
      (error "Unknown weekday keyword: ~A" firstweekday)))

(defun monthrange (year month &key (firstweekday *first-weekday*))
  "Return (values first-weekday-number days-in-month) for the given month.
first-weekday-number is relative to the configured first weekday."
  (let* ((ts (encode-timestamp 0 0 0 0 1 month year :timezone +utc-zone+))
         (iso-dow (mod (1- (timestamp-day-of-week ts :timezone +utc-zone+)) 7))
         (first-dow (mod (- iso-dow (resolve-weekday-offset firstweekday)) 7)))
    (values first-dow (days-in-month month year))))

(defun month-calendar (year month &key (firstweekday *first-weekday*))
  "Return a list of week-lists for the given month.
Each week is a list of 7 day numbers (0 for padding cells)."
  (multiple-value-bind (first-dow ndays)
      (monthrange year month :firstweekday firstweekday)
    (let* ((grid (append (make-list first-dow :initial-element 0)
                         (loop for d from 1 to ndays collect d)))
           (pad-needed (mod (- 7 (mod (length grid) 7)) 7))
           (grid (append grid (make-list pad-needed :initial-element 0))))
      (loop for i from 0 below (length grid) by 7
            collect (subseq grid i (+ i 7))))))

(defun year-calendar (year &key (width 3) (firstweekday *first-weekday*))
  "Return a list of rows, each row a list of month-calendars.
WIDTH controls months per row (default 3)."
  (let ((months (loop for m from 1 to 12
                      collect (month-calendar year m :firstweekday firstweekday))))
    (loop for i from 0 below 12 by width
          collect (subseq months i (min (+ i width) 12)))))

;;; --- Text formatting ---

(defun weekday-names (&key (firstweekday *first-weekday*) (style :short))
  "Return a list of 7 weekday name strings starting at FIRSTWEEKDAY.

STYLE is one of:
  :short  — \"Mo\" \"Tu\" … \"Su\"
  :medium — \"Mon\" \"Tue\" … \"Sun\"
  :long   — \"Monday\" \"Tuesday\" … \"Sunday\"

FIRSTWEEKDAY defaults to *first-weekday* (:monday by default)."
  (let* ((names (ecase style
                  (:short +short-day-names-2+)
                  (:medium +short-day-names-3+)
                  (:long +long-day-names+)))
         (offset (resolve-weekday-offset firstweekday)))
    (append (nthcdr offset names) (subseq names 0 offset))))

(defun rotated-day-names (column-width &optional (firstweekday *first-weekday*))
  "Return day name abbreviations rotated to start at firstweekday."
  (weekday-names :firstweekday firstweekday
                 :style (if (>= column-width 3) :medium :short)))

(defun format-week-header (&key (firstweekday *first-weekday*) (column-width 2))
  "Return the weekday header row string."
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (name) (format nil "~V@A" column-width name))
                  (rotated-day-names column-width firstweekday))))

(defun format-month (year month &key (firstweekday *first-weekday*)
                                     (column-width 2) stream)
  "Format a text calendar for one month. Returns string or writes to STREAM."
  (let* ((cal (month-calendar year month :firstweekday firstweekday))
         (header (format-week-header :firstweekday firstweekday
                                     :column-width column-width))
         (title (format nil "~A ~D" (aref +month-names+ month) year))
         (pad (max 0 (floor (- (length header) (length title)) 2)))
         (lines (list header
                      (format nil "~A~A" (make-string pad :initial-element #\Space) title))))
    (dolist (week cal)
      (push (format nil "~{~A~^ ~}"
                    (mapcar (lambda (day)
                              (if (zerop day)
                                  (make-string column-width :initial-element #\Space)
                                  (format nil "~VD" column-width day)))
                            week))
            lines))
    (let ((result (format nil "~{~A~%~}" (nreverse lines))))
      (if stream
          (progn (write-string result stream) nil)
          result))))

(defun format-year (year &key (months-per-row 3) (spacing 2) stream
                              (firstweekday *first-weekday*))
  "Format a full year text calendar."
  (let* ((month-width (length (format-week-header :firstweekday firstweekday)))
         (row-width (+ (* months-per-row month-width)
                       (* (max 0 (1- months-per-row)) spacing)))
         (sep (make-string spacing :initial-element #\Space))
         (row-fmt (format nil "~~{~~A~~^~A~~}" sep))
         (title (format nil "~D" year))
         (title-pad (max 0 (floor (- row-width (length title)) 2)))
         (lines (list "" (format nil "~A~A" (make-string title-pad :initial-element #\Space) title))))
    (loop for start from 1 to 12 by months-per-row
          do (let* ((month-lines
                      (loop for m from start below (min (+ start months-per-row) 13)
                            for s = (format-month year m :firstweekday firstweekday)
                            collect (uiop:split-string (string-right-trim '(#\Newline) s)
                                                       :separator '(#\Newline))))
                    (max-lines (reduce #'max month-lines :key #'length)))
               (loop for i from 0 below max-lines
                     do (push (format nil row-fmt
                                      (mapcar (lambda (ml)
                                                (format nil "~VA" month-width (or (nth i ml) "")))
                                              month-lines))
                              lines))
               (push "" lines)))
    (let ((result (format nil "~{~A~%~}" (nreverse lines))))
      (if stream
          (progn (write-string result stream) nil)
          result))))

(defun print-month (year month &key (firstweekday *first-weekday*))
  "Print a text calendar for one month to *standard-output*."
  (format-month year month :firstweekday firstweekday
                           :stream *standard-output*))

(defun print-year (year &key (firstweekday *first-weekday*))
  "Print a full year calendar to *standard-output*."
  (format-year year :firstweekday firstweekday :stream *standard-output*))

;;; --- HTML output ---

(defun escape-html-attr (s)
  "Escape special characters for safe interpolation inside an HTML attribute."
  (with-output-to-string (out)
    (loop for ch across s
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\" (write-string "&quot;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (otherwise (write-char ch out))))))

(defun format-month-html (year month &key (firstweekday *first-weekday*)
                                          css-classes)
  "Return an HTML table string for one month's calendar."
  (let* ((cal (month-calendar year month :firstweekday firstweekday))
         (day-classes (or css-classes +css-day-classes+))
         (offset (resolve-weekday-offset firstweekday))
         (rotated-classes (append (nthcdr offset day-classes)
                                  (subseq day-classes 0 offset)))
         (day-names (rotated-day-names 2 firstweekday)))
    (with-output-to-string (out)
      (format out "<table class=\"month\">~%<thead>~%")
      (format out "<tr class=\"month-name\"><th colspan=\"7\">~A ~D</th></tr>~%<tr>"
              (aref +month-names+ month) year)
      (loop for name in day-names
            for cls in rotated-classes
            do (format out "<th class=\"~A\">~A</th>" (escape-html-attr cls) name))
      (format out "</tr>~%</thead>~%<tbody>~%")
      (dolist (week cal)
        (format out "<tr>")
        (loop for day in week
              for cls in rotated-classes
              do (if (zerop day)
                     (format out "<td class=\"noday\">&nbsp;</td>")
                     (format out "<td class=\"~A\">~D</td>" (escape-html-attr cls) day)))
        (format out "</tr>~%"))
      (format out "</tbody>~%</table>"))))

(defun format-year-html (year &key (width 3) (firstweekday *first-weekday*) css)
  "Return HTML for a full year calendar."
  (with-output-to-string (out)
    (when css
      (format out "<link rel=\"stylesheet\" href=\"~A\">~%" (escape-html-attr css)))
    (format out "<div class=\"year-calendar\">~%<h1>~D</h1>~%" year)
    (loop for start from 1 to 12 by width
          do (format out "<div class=\"month-row\">~%")
             (loop for m from start below (min (+ start width) 13)
                   do (write-string (format-month-html year m :firstweekday firstweekday) out)
                      (terpri out))
             (format out "</div>~%"))
    (format out "</div>")))

;;; --- Iteration helpers ---

(defun iter-month-days (year month &key (firstweekday *first-weekday*))
  "Return a flat list of (day . weekday) pairs for the full calendar grid.
Day = 0 for padding, 1-31 for real days. Weekday = 0-6 relative to *first-weekday*."
  (loop for week in (month-calendar year month :firstweekday firstweekday)
        append (loop for day in week
                     for col from 0
                     collect (cons day col))))

(defun iter-month-dates (year month &key (firstweekday *first-weekday*))
  "Return a flat list of timestamps (or NIL for padding) for the full calendar grid."
  (loop for week in (month-calendar year month :firstweekday firstweekday)
        append (loop for day in week
                     collect (unless (zerop day)
                               (ensure-toki
                                (encode-timestamp 0 0 0 0 day month year
                                                  :timezone +utc-zone+))))))
