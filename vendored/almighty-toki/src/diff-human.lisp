(defpackage #:almighty-toki/diff-human
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:resolve-tz-or-default)
  (:import-from #:almighty-toki/local-time
                #:now
                #:timestamp-difference
                #:with-decoded-timestamp)
  (:export #:diff-for-humans))

(in-package #:almighty-toki/diff-human)

(defun pluralize (n unit)
  (format nil "~D ~A~:[s~;~]" n unit (= n 1)))

(defun diff-for-humans (ts &key other absolute timezone)
  "Return a human-readable string describing the time difference.
Without :OTHER, compares to now. With :OTHER, compares to that timestamp.
With :ABSOLUTE T, omits direction words."
  (let* ((tz (resolve-tz-or-default timezone))
         (reference (or other (now)))
         (diff-seconds (timestamp-difference reference ts))
         (abs-seconds (abs diff-seconds))
         (past-p (> diff-seconds 0)))  ; ts is before reference
    (multiple-value-bind (count unit-name)
        (cond
          ((< abs-seconds 60)
           (values 0 nil))
          ((< abs-seconds 3600)
           (values (truncate abs-seconds 60) "minute"))
          ((< abs-seconds 86400)
           (values (truncate abs-seconds 3600) "hour"))
          ((< abs-seconds 604800)
           (values (truncate abs-seconds 86400) "day"))
          ((< abs-seconds 2419200)
           (values (truncate abs-seconds 604800) "week"))
          (t
           (multiple-value-bind (earlier later)
               (if past-p
                   (values ts reference)
                   (values reference ts))
             (with-decoded-timestamp (:day d-e :month m-e :year y-e :timezone tz) earlier
               (with-decoded-timestamp (:day d-l :month m-l :year y-l :timezone tz) later
                 (let ((months (+ (* (- y-l y-e) 12) (- m-l m-e))))
                   (when (< d-l d-e)
                     (decf months))
                   (cond
                     ((>= months 12) (values (truncate months 12) "year"))
                     ((>= months 1) (values months "month"))
                     (t (values (truncate abs-seconds 604800) "week")))))))))
      (if (null unit-name)
          "just now"
          (let ((label (pluralize count unit-name)))
            (cond
              (absolute label)
              ((null other) (format nil (if past-p "~A ago" "in ~A") label))
              (t (format nil (if past-p "~A before" "~A after") label))))))))
