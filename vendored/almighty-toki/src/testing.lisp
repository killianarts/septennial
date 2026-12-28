(defpackage #:almighty-toki/testing
  (:use #:cl)
  (:import-from #:almighty-toki/arithmetic
                #:add)
  (:import-from #:almighty-toki/local-time
                #:*clock*
                #:clock-now
                #:clock-today
                #:timestamp+
                #:timestamp-difference
                #:clone-timestamp
                #:sec-of
                #:nsec-of)
  (:export #:with-frozen-time
           #:with-time-travel))

(in-package #:almighty-toki/testing)

;;; --- Custom clocks ---

(defstruct custom-clock)

(defmethod clock-today ((clock custom-clock))
  (let ((ts (clone-timestamp (clock-now clock))))
    (setf (sec-of ts) 0
          (nsec-of ts) 0)
    ts))

(defstruct (frozen-clock (:include custom-clock))
  (timestamp (error "timestamp required")))

(defmethod clock-now ((clock frozen-clock))
  (frozen-clock-timestamp clock))

(defstruct (offset-clock (:include custom-clock))
  (offset-seconds 0 :type number)
  (base-clock nil))

(defmethod clock-now ((clock offset-clock))
  (timestamp+ (clock-now (or (offset-clock-base-clock clock)
                             (make-instance 'almighty-toki/local-time::clock)))
              (offset-clock-offset-seconds clock) :sec))

;;; --- Macros ---

(defmacro with-frozen-time ((ts) &body body)
  "Execute BODY with the clock frozen at timestamp TS.
All calls to (now) and (today) will return the frozen time."
  `(let ((*clock* (make-frozen-clock :timestamp ,ts)))
     ,@body))

(defun make-time-travel-clock (&key (years 0) (months 0) (days 0)
                                    (hours 0) (minutes 0) (seconds 0)
                                    freeze)
  (let* ((base-clock *clock*)
         (base-now (clock-now base-clock))
         (target (add base-now
                      :years years :months months :days days
                      :hours hours :minutes minutes :seconds seconds)))
    (if freeze
        (make-frozen-clock :timestamp target)
        (make-offset-clock :offset-seconds (round (timestamp-difference target base-now))
                           :base-clock base-clock))))

(defmacro with-time-travel ((&rest args &key days hours minutes seconds years months freeze)
                            &body body)
  "Execute BODY with the clock offset by the specified duration.
Without :FREEZE, the clock continues ticking from the offset point.
With :FREEZE T, the clock is frozen at the offset point."
  (declare (ignore days hours minutes seconds years months freeze))
  `(let ((*clock* (make-time-travel-clock ,@args)))
     ,@body))
