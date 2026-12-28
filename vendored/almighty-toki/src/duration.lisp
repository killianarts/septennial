(defpackage #:almighty-toki/duration
  (:use #:cl)
  (:import-from #:almighty-toki/arithmetic
                #:add)
  (:import-from #:almighty-toki/local-time
                #:timestamp-to-unix
                #:nsec-of
                #:+seconds-per-minute+
                #:+seconds-per-hour+
                #:+seconds-per-day+)
  (:export #:duration
           #:toki-
           #:toki+
           #:duration-years
           #:duration-months
           #:duration-weeks
           #:duration-days
           #:duration-hours
           #:duration-minutes
           #:duration-seconds
           #:duration-nanoseconds
           #:in-years
           #:in-months
           #:in-weeks
           #:in-days
           #:in-hours
           #:in-minutes
           #:in-seconds
           #:total-seconds
           #:in-words
           #:duration+
           #:duration-
           #:duration-zerop
           #:duration-negate))

(in-package #:almighty-toki/duration)

;;; Approximation constants
(defconstant +seconds-per-week+ 604800)
(defconstant +days-per-year+ 365.25d0)
(defconstant +days-per-month+ (/ 365.25d0 12))

(defstruct (duration (:constructor duration)
                     (:conc-name duration-))
  (years 0 :type integer)
  (months 0 :type integer)
  (weeks 0 :type integer)
  (days 0 :type integer)
  (hours 0 :type integer)
  (minutes 0 :type integer)
  (seconds 0 :type integer)
  (nanoseconds 0 :type integer))

(setf (documentation 'duration 'function)
      "Create a duration with the specified components.")

(defun total-seconds (dur)
  "Return total seconds represented by DUR, using approximations for months/years.
Returns an integer when possible (no fractional components), otherwise a double-float."
  (let ((has-approx (or (not (zerop (duration-years dur)))
                        (not (zerop (duration-months dur)))))
        (whole-secs (+ (* (duration-weeks dur) +seconds-per-week+)
                       (* (duration-days dur) +seconds-per-day+)
                       (* (duration-hours dur) +seconds-per-hour+)
                       (* (duration-minutes dur) +seconds-per-minute+)
                       (duration-seconds dur)))
        (ns (duration-nanoseconds dur)))
    (if has-approx
        (+ (* (duration-years dur) +days-per-year+ +seconds-per-day+)
           (* (duration-months dur) +days-per-month+ +seconds-per-day+)
           whole-secs
           (/ ns 1000000000.0d0))
        (cond
          ((zerop ns) whole-secs)
          ((zerop (mod ns 1000000000)) (+ whole-secs (/ ns 1000000000)))
          (t (+ whole-secs (/ ns 1000000000.0d0)))))))

(defun in-years (dur)
  "Return approximate total years (truncated)."
  (truncate (total-seconds dur) (* +seconds-per-day+ +days-per-year+)))

(defun in-months (dur)
  "Return approximate total months (truncated)."
  (truncate (total-seconds dur) (* +seconds-per-day+ +days-per-month+)))

(defun in-weeks (dur)
  "Return total weeks (truncated)."
  (truncate (total-seconds dur) +seconds-per-week+))

(defun in-days (dur)
  "Return total days (truncated)."
  (truncate (total-seconds dur) +seconds-per-day+))

(defun in-hours (dur)
  "Return total hours (truncated)."
  (truncate (total-seconds dur) +seconds-per-hour+))

(defun in-minutes (dur)
  "Return total minutes (truncated)."
  (truncate (total-seconds dur) +seconds-per-minute+))

(defun in-seconds (dur)
  "Return total seconds (truncated)."
  (truncate (total-seconds dur)))

(defun toki- (t1 t2 &key (absolute t))
  "Compute the duration between two timestamps, or subtract a duration from a timestamp.
When ABSOLUTE is T (default), always returns a positive duration."
  (etypecase t2
    (almighty-toki/local-time:timestamp
     (let* ((ns1 (+ (* (timestamp-to-unix t1) 1000000000) (nsec-of t1)))
            (ns2 (+ (* (timestamp-to-unix t2) 1000000000) (nsec-of t2)))
            (diff-ns (- ns1 ns2))
            (sign (if (and (not absolute) (minusp diff-ns)) -1 1)))
       (multiple-value-bind (abs-secs rem-ns) (truncate (abs diff-ns) 1000000000)
         (multiple-value-bind (total-days rem-days) (truncate abs-secs +seconds-per-day+)
           (multiple-value-bind (total-hours rem-hours) (truncate rem-days +seconds-per-hour+)
             (multiple-value-bind (total-minutes total-secs) (truncate rem-hours +seconds-per-minute+)
               (duration :days (* sign total-days)
                         :hours (* sign total-hours)
                         :minutes (* sign total-minutes)
                         :seconds (* sign total-secs)
                         :nanoseconds (* sign rem-ns))))))))
    (duration
     (toki+ t1 (duration-negate t2)))))

(defun toki+ (timestamp dur)
  "Add a duration to a timestamp, returning a new toki."
  (add timestamp
       :years (duration-years dur)
       :months (duration-months dur)
       :weeks (duration-weeks dur)
       :days (duration-days dur)
       :hours (duration-hours dur)
       :minutes (duration-minutes dur)
       :seconds (duration-seconds dur)
       :nanoseconds (duration-nanoseconds dur)))

(defun duration+ (d1 d2)
  "Add two durations component-wise."
  (duration :years (+ (duration-years d1) (duration-years d2))
            :months (+ (duration-months d1) (duration-months d2))
            :weeks (+ (duration-weeks d1) (duration-weeks d2))
            :days (+ (duration-days d1) (duration-days d2))
            :hours (+ (duration-hours d1) (duration-hours d2))
            :minutes (+ (duration-minutes d1) (duration-minutes d2))
            :seconds (+ (duration-seconds d1) (duration-seconds d2))
            :nanoseconds (+ (duration-nanoseconds d1) (duration-nanoseconds d2))))

(defun duration- (d1 d2)
  "Subtract D2 from D1 component-wise."
  (duration+ d1 (duration-negate d2)))

(defun duration-zerop (dur)
  "Return T if all components of DUR are zero."
  (and (zerop (duration-years dur))
       (zerop (duration-months dur))
       (zerop (duration-weeks dur))
       (zerop (duration-days dur))
       (zerop (duration-hours dur))
       (zerop (duration-minutes dur))
       (zerop (duration-seconds dur))
       (zerop (duration-nanoseconds dur))))

(defun duration-negate (dur)
  "Return a new duration with all components negated."
  (duration :years (- (duration-years dur))
            :months (- (duration-months dur))
            :weeks (- (duration-weeks dur))
            :days (- (duration-days dur))
            :hours (- (duration-hours dur))
            :minutes (- (duration-minutes dur))
            :seconds (- (duration-seconds dur))
            :nanoseconds (- (duration-nanoseconds dur))))

(defun pluralize (n unit)
  "Return \"N unit\" or \"N units\" as appropriate."
  (format nil "~D ~A~:[s~;~]" n unit (= n 1)))

(defun in-words (dur)
  "Return a human-readable string representation of DUR."
  (let ((entries nil))
    (macrolet ((check (accessor name)
                 `(let ((v (,accessor dur)))
                    (unless (zerop v)
                      (push (cons v ,name) entries)))))
      (check duration-years "year")
      (check duration-months "month")
      (check duration-weeks "week")
      (check duration-days "day")
      (check duration-hours "hour")
      (check duration-minutes "minute")
      (check duration-seconds "second")
      (check duration-nanoseconds "nanosecond"))
    (if (null entries)
        "0 seconds"
        (let* ((ordered (nreverse entries))
               (all-neg (every (lambda (e) (minusp (car e))) ordered)))
          (format nil "~:[~;-~]~{~A~^ ~}"
                  all-neg
                  (mapcar (lambda (e)
                            (let ((v (car e)) (u (cdr e)))
                              (if (and (not all-neg) (minusp v))
                                  (format nil "-~A" (pluralize (abs v) u))
                                  (pluralize (abs v) u))))
                          ordered))))))

(defmethod print-object ((dur duration) stream)
  (print-unreadable-object (dur stream :type t)
    (write-string (in-words dur) stream)))
