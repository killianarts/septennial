(defpackage #:almighty-toki/creation
  (:use #:cl)
  (:import-from #:almighty-toki/local-time
                #:timestamp
                #:encode-timestamp
                #:now
                #:timestamp+
                #:timestamp-
                #:timestamp-minimize-part
                #:unix-to-timestamp
                #:*default-timezone*
                #:+utc-zone+)
  (:export #:toki
           #:today
           #:tomorrow
           #:yesterday
           #:from-timestamp
           #:ensure-toki))

(in-package #:almighty-toki/creation)

(defvar *default-timezone-initialized-p* nil)

(unless *default-timezone-initialized-p*
  (setf *default-timezone* +utc-zone+
        *default-timezone-initialized-p* t))

(defclass toki (timestamp) ()
  (:documentation "A timestamp subclass for almighty-toki. Inherits all local-time
functionality with no extra slots."))

(defun ensure-toki (timestamp)
  "Convert a almighty-toki/local-time:timestamp to a toki instance. If already a toki, return as-is."
  (if (typep timestamp 'toki)
      timestamp
      (change-class (almighty-toki/local-time:clone-timestamp timestamp) 'toki)))

(defvar *timezone-repository-loaded-p* nil)

(defun ensure-timezone-repository ()
  (unless *timezone-repository-loaded-p*
    (almighty-toki/local-time:reread-timezone-repository)
    (setf *timezone-repository-loaded-p* t)))

(defun resolve-tz (tz)
  "Resolve TZ to a timezone object. Accepts string names or timezone objects."
  (etypecase tz
    (almighty-toki/local-time::timezone tz)
    (string
     (cond
       ((string-equal tz "UTC") almighty-toki/local-time:+utc-zone+)
       ((string-equal tz "GMT") almighty-toki/local-time:+gmt-zone+)
       (t
        (ensure-timezone-repository)
        (or (almighty-toki/local-time:find-timezone-by-location-name tz)
            (error "Unknown timezone: ~A" tz)))))))

(defun resolve-tz-or-default (tz)
  "Resolve TZ if non-NIL, otherwise return *default-timezone*."
  (if tz (resolve-tz tz) *default-timezone*))

(defun toki (year &optional (month 1) (day 1) &rest keys)
  "Create a toki timestamp. Year is required; month and day default to 1,
time components default to 0.
Keyword arguments: :hour :minute :second :nsec :timezone."
  ;; &rest + destructuring-bind avoids mixing &optional and &key (SBCL style-warning).
  (destructuring-bind (&key (hour 0) (minute 0) (second 0) (nsec 0) timezone)
      keys
    (ensure-toki
     (encode-timestamp nsec second minute hour day month year
                       :timezone (resolve-tz-or-default timezone)))))

(defun today (&key timezone)
  "Return midnight of today as a toki, timezone-aware."
  (ensure-toki
   (timestamp-minimize-part (now) :hour :timezone (resolve-tz-or-default timezone))))

(defun tomorrow (&key timezone)
  "Return midnight of tomorrow as a toki."
  (let ((tz (resolve-tz-or-default timezone)))
    (ensure-toki (timestamp+ (today :timezone tz) 1 :day tz))))

(defun yesterday (&key timezone)
  "Return midnight of yesterday as a toki."
  (let ((tz (resolve-tz-or-default timezone)))
    (ensure-toki (timestamp- (today :timezone tz) 1 :day tz))))

(defun from-timestamp (unix-seconds &key timezone)
  "Convert a Unix timestamp (seconds since epoch) to a toki."
  (when timezone (resolve-tz timezone))
  (ensure-toki (unix-to-timestamp unix-seconds)))
