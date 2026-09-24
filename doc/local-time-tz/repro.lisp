;;;; repro.lisp --- Two timezone defects in local-time, reproduced.
;;;;
;;;; Depends on local-time and nothing else.  Run it with:
;;;;
;;;;   sbcl --noinform --non-interactive --load repro.lisp
;;;;   ccl --batch --quiet --load repro.lisp
;;;;
;;;; Both defects are silent: no error, no warning, just a wrong offset.
;;;;
;;;;   A. After the last transition in the file (2037 for most zones), the
;;;;      subzone in force at that moment is frozen forever.  Whether that
;;;;      looks like "DST never returns" or "DST never ends" depends only on
;;;;      which way the zone's final transition happened to go.  The rule
;;;;      that says what should happen is in the file, in the POSIX TZ
;;;;      footer, and is never read.
;;;;
;;;;   B. Before the first transition in the file, the offset of the first
;;;;      transition is used rather than the zone's LMT record.  The file
;;;;      carries LMT as subzone 0 and it is never selected.
;;;;
;;;; The two have different causes and different fixes; see the writeup.

(require :asdf)
(asdf:load-system "local-time")

(defpackage #:local-time-tz-repro
  (:use #:cl)
  (:local-nicknames (#:lt #:local-time)))

(in-package #:local-time-tz-repro)

(lt:reread-timezone-repository)

(defparameter *zones*
  '("America/New_York" "Asia/Jerusalem" "Europe/London" "Australia/Sydney"))

(defun tz (name) (lt:find-timezone-by-location-name name))

(defun june (year)
  (lt:encode-timestamp 0 0 0 12 15 6 year :timezone lt:+utc-zone+))

(defun december (year)
  (lt:encode-timestamp 0 0 0 12 15 12 year :timezone lt:+utc-zone+))

(defun rule (name)
  "(VALUES OFFSET DST ABBREV) for NAME at TIMESTAMP."
  (lambda (timestamp) (lt:timestamp-subtimezone timestamp (tz name))))

(defun banner (text)
  (format t "~&~%~a~%~a~%" text (make-string (length text) :initial-element #\=)))

;;; ------------------------------------------------------------------
;;; The zoneinfo file says what should happen.  Read it directly, so the
;;; report does not depend on trusting local-time's own parse.

(defun tzfile-path (name)
  (merge-pathnames name local-time::*default-timezone-repository-path*))

(defun tzfile-version (name)
  "The TZif version byte: #\\Nul for v1, otherwise #\\2, #\\3 or #\\4."
  (with-open-file (in (tzfile-path name) :element-type '(unsigned-byte 8))
    (file-position in 4)
    (code-char (read-byte in))))

(defun tzfile-footer (name)
  "The POSIX TZ rule at the end of a v2+ file: the zone's behaviour after
the last enumerated transition, stated as a rule rather than a table."
  (with-open-file (in (tzfile-path name) :element-type '(unsigned-byte 8))
    (let* ((size (file-length in))
           (tail-length (min 64 size))
           (buffer (make-array tail-length :element-type '(unsigned-byte 8))))
      (file-position in (- size tail-length))
      (read-sequence buffer in)
      (let* ((text (map 'string #'code-char buffer))
             (end (position #\Newline text :from-end t))
             (start (and end (position #\Newline text :from-end t :end end))))
        (when (and start end) (subseq text (1+ start) end))))))

(defun last-transition (name)
  (let ((transitions (local-time::timezone-transitions (tz name))))
    (when (plusp (length transitions))
      (lt:unix-to-timestamp (aref transitions (1- (length transitions)))))))

(defun year-of (timestamp)
  (nth-value 6 (lt:decode-timestamp timestamp :timezone lt:+utc-zone+)))

(banner "What the files contain")

(format t "~&~20a ~8a ~14a ~a~%" "zone" "TZif" "last in table" "POSIX footer rule")
(dolist (name *zones*)
  (format t "~20a ~8a ~14a ~a~%"
          name
          (let ((v (tzfile-version name)))
            (if (char= v (code-char 0)) "1" (string v)))
          (let ((last (last-transition name)))
            (if last (format nil "~d" (year-of last)) "none"))
          (or (tzfile-footer name) "(none)")))

(format t "~&~%Every file is TZif v2 or v3 and carries a footer rule.  The footer is~%")
(format t "the zone's behaviour after the table ends, stated as a rule because~%")
(format t "tzdata deliberately stops enumerating transitions in 2037.~%")

;;; ------------------------------------------------------------------
;;; Defect A: daylight saving stops after the table ends.

(banner "Defect A: the last subzone is frozen forever")

(defun dst-marker (name month year)
  (multiple-value-bind (offset dst)
      (lt:timestamp-subtimezone
       (lt:encode-timestamp 0 0 0 12 15 month year :timezone lt:+utc-zone+)
       (tz name))
    (declare (ignore offset))
    (if dst "D" "S")))

(defun print-year-grid (year note)
  (format t "~&~%Every month of ~d~@[ -- ~a~]~%~%" year note)
  (format t "~20a" "zone")
  (loop for month from 1 to 12 do (format t "~3d" month))
  (terpri)
  (dolist (name *zones*)
    (format t "~20a" name)
    (loop for month from 1 to 12
          do (format t "~3a" (dst-marker name month year)))
    (terpri)))

(print-year-grid 2030 "inside the table, where the zones alternate correctly")
(print-year-grid 2039 "past the end of the table")

(format t "~&~%D = daylight, S = standard.  After the table ends every zone is~%")
(format t "stuck on one letter for the whole year.  Which letter depends only~%")
(format t "on the direction of its final transition:~%~%")

(dolist (name *zones*)
  (let* ((timezone (tz name))
         (transitions (local-time::timezone-transitions timezone))
         (indexes (local-time::timezone-indexes timezone))
         (last (1- (length transitions)))
         (subzone (aref (local-time::timezone-subzones timezone) (aref indexes last))))
    (format t "  ~20a last transition ~d -> ~a, dst=~:[no~;yes~] -- frozen here~%"
            name (year-of (lt:unix-to-timestamp (aref transitions last)))
            (local-time::subzone-abbrev subzone)
            (local-time::subzone-daylight-p subzone))))

(format t "~&~%So northern zones look like they lost daylight saving and~%")
(format t "Australia/Sydney looks like it never leaves it: from 2038 on it is~%")
(format t "permanently an hour ahead of where it should be for half the year.~%")
(format t "~%The footer rule for America/New_York is ~a, which says daylight~%"
        (tzfile-footer "America/New_York"))
(format t "time runs from the second Sunday in March to the first Sunday in~%")
(format t "November, indefinitely.  That rule is never consulted.~%")

;;; ------------------------------------------------------------------
;;; Defect B: the LMT record is never selected.

(banner "Defect B: local mean time is never used")

(format t "~&Before its first transition a zone kept local mean time.  Every~%")
(format t "zoneinfo file carries that as subzone 0.  local-time instead uses~%")
(format t "the subzone of the *first transition*, which is a later invention.~%~%")
(format t "~20a ~16a ~16a ~8a~%" "zone" "file's subzone 0" "reported for 1700" "error")

(dolist (name *zones*)
  (let* ((timezone (tz name))
         (lmt (aref (local-time::timezone-subzones timezone) 0))
         (expected (local-time::subzone-offset lmt)))
    (multiple-value-bind (offset dst abbrev)
        (lt:timestamp-subtimezone
         (lt:encode-timestamp 0 0 0 12 15 6 1700 :timezone lt:+utc-zone+)
         timezone)
      (declare (ignore dst))
      (format t "~20a ~4a ~10d ~4a ~10d ~8d~%"
              name (local-time::subzone-abbrev lmt) expected
              abbrev offset (abs (- offset expected))))))

(format t "~&~%The error is small for zones whose first transition was close to~%")
(format t "local mean time, and large where it was not -- which makes it easy~%")
(format t "to miss in testing.~%")

;;; ------------------------------------------------------------------

(banner "Summary")

(let ((a 0) (b 0))
  (dolist (name *zones*)
    ;; A zone is frozen if all twelve months of 2039 report the same state.
    (let ((markers (loop for month from 1 to 12 collect (dst-marker name month 2039))))
      (when (every #'string= markers (rest (append markers (list (first markers)))))
        (incf a)))
    (let* ((timezone (tz name))
           (expected (local-time::subzone-offset
                      (aref (local-time::timezone-subzones timezone) 0))))
      (unless (= expected (lt:timestamp-subtimezone
                           (lt:encode-timestamp 0 0 0 12 15 6 1700 :timezone lt:+utc-zone+)
                           timezone))
        (incf b))))
  (format t "~&Defect A: ~d of ~d zones are frozen in one state for all of 2039.~%"
          a (length *zones*))
  (format t "Defect B: ~d of ~d zones report the wrong offset for 1700.~%"
          b (length *zones*))
  (format t "~%local-time version: ~a~%"
          (asdf:component-version (asdf:find-system "local-time"))))
