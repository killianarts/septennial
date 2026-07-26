(defpackage :cl-hebcal
  (:use :cl)
  ;; (:import-from :local-time :parse-timestring)
  (:local-nicknames (:lt :local-time)
                    (:dtp :cl-date-time-parser)
                    (:ltd :local-time-duration))
  (:export #:tz #:timestamp))
