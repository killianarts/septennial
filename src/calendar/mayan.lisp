;;;; mayan.lisp --- The Mayan long count, haab and tzolkin.
;;;;
;;;; Ported from Dershowitz, Reingold & Clamen; see utils.lisp for the
;;;; citation.
;;;;
;;;; All three Mayan cycles are pure modular arithmetic, so none of them
;;;; ever needed a search; these are carried over unchanged.

(uiop:define-package #:calendar/mayan
  (:use #:cl)
  (:import-from #:calendar/utils
                #:adjusted-mod)
  (:export #:mayan-days-before-absolute-zero
           #:absolute-from-mayan-long-count
           #:mayan-long-count-from-absolute
           #:*mayan-haab-at-epoch*
           #:mayan-haab-from-absolute
           #:mayan-haab-difference
           #:mayan-haab-on-or-before
           #:*mayan-tzolkin-at-epoch*
           #:mayan-tzolkin-from-absolute
           #:mayan-tzolkin-difference
           #:mayan-tzolkin-on-or-before
           #:mayan-haab-tzolkin-on-or-before))

(in-package #:calendar/mayan)

(defconstant mayan-days-before-absolute-zero 1137140
  "Number of days of the Mayan calendar epoch before absolute day 0,
according to the Goodman-Martinez-Thompson correlation.")

(defun absolute-from-mayan-long-count (count)
  "Absolute date corresponding to the Mayan long COUNT, a list
 (baktun katun tun uinal kin)."
  (+ (* (first count) 144000)                 ; Baktun.
     (* (second count) 7200)                  ; Katun.
     (* (third count) 360)                    ; Tun.
     (* (fourth count) 20)                    ; Uinal.
     (fifth count)                            ; Kin (days).
     (- mayan-days-before-absolute-zero)))

(defun mayan-long-count-from-absolute (date)
  "Mayan long count of absolute DATE."
  (multiple-value-bind (baktun day-of-baktun)
      (floor (+ date mayan-days-before-absolute-zero) 144000)
    (multiple-value-bind (katun day-of-katun) (floor day-of-baktun 7200)
      (multiple-value-bind (tun day-of-tun) (floor day-of-katun 360)
        (multiple-value-bind (uinal kin) (floor day-of-tun 20)
          (list baktun katun tun uinal kin))))))

(defparameter *mayan-haab-at-epoch* '(8 18)
  "Haab date (day month) of the Mayan epoch.")

(defun mayan-haab-from-absolute (date)
  "Mayan haab date (day month) of absolute DATE."
  (let ((day-of-haab
          (mod (+ date
                  mayan-days-before-absolute-zero
                  (first *mayan-haab-at-epoch*)
                  (* 20 (1- (second *mayan-haab-at-epoch*))))
               365)))
    (multiple-value-bind (month day) (floor day-of-haab 20)
      (list day (1+ month)))))

(defun mayan-haab-difference (date1 date2)
  "Number of days from Mayan haab DATE1 to the next occurrence of haab DATE2."
  (mod (+ (* 20 (- (second date2) (second date1)))
          (- (first date2) (first date1)))
       365))

(defun mayan-haab-on-or-before (haab date)
  "Absolute date of the latest date on or before absolute DATE that is Mayan
haab date HAAB."
  (- date
     (mod (- date (mayan-haab-difference (mayan-haab-from-absolute 0) haab))
          365)))

(defparameter *mayan-tzolkin-at-epoch* '(4 20)
  "Tzolkin date (number name) of the Mayan epoch.")

(defun mayan-tzolkin-from-absolute (date)
  "Mayan tzolkin date (number name) of absolute DATE."
  (let ((long-count (+ date mayan-days-before-absolute-zero)))
    (list (adjusted-mod (+ long-count (first *mayan-tzolkin-at-epoch*)) 13)
          (adjusted-mod (+ long-count (second *mayan-tzolkin-at-epoch*)) 20))))

(defun mayan-tzolkin-difference (date1 date2)
  "Number of days from Mayan tzolkin DATE1 to the next occurrence of
tzolkin DATE2."
  (let ((number-difference (- (first date2) (first date1)))
        (name-difference (- (second date2) (second date1))))
    (mod (+ number-difference
            (* 13 (mod (* 3 (- number-difference name-difference)) 20)))
         260)))

(defun mayan-tzolkin-on-or-before (tzolkin date)
  "Absolute date of the latest date on or before absolute DATE that is Mayan
tzolkin date TZOLKIN."
  (- date
     (mod (- date (mayan-tzolkin-difference (mayan-tzolkin-from-absolute 0)
                                            tzolkin))
          260)))

(defun mayan-haab-tzolkin-on-or-before (haab tzolkin date)
  "Absolute date of the latest date on or before absolute DATE that is both
Mayan haab date HAAB and tzolkin date TZOLKIN.  Returns NIL if that
combination is impossible -- only one pairing in five ever occurs."
  (let* ((haab-difference
           (mayan-haab-difference (mayan-haab-from-absolute 0) haab))
         (tzolkin-difference
           (mayan-tzolkin-difference (mayan-tzolkin-from-absolute 0) tzolkin))
         (difference (- tzolkin-difference haab-difference)))
    (when (= (mod difference 5) 0)
      (- date
         (mod (- date (+ haab-difference (* 365 difference)))
              18980)))))                      ; The 52-year calendar round.
