(defpackage #:almighty-toki/iteration
  (:use #:cl)
  (:import-from #:almighty-toki/boundaries
                #:start-of
                #:end-of)
  (:import-from #:almighty-toki/creation
                #:ensure-toki)
  (:export #:span
           #:year-span
           #:month-span
           #:week-span
           #:day-span
           #:time-loop))

(in-package #:almighty-toki/iteration)

(defun span (ts unit &key timezone)
  "Return (values start end) for the time period UNIT containing TS."
  (values (start-of ts unit :timezone timezone)
          (end-of ts unit :timezone timezone)))

(defun year-span (ts &key timezone)
  "Return (values start end) for the year containing TS."
  (span ts :year :timezone timezone))

(defun month-span (ts &key timezone)
  "Return (values start end) for the month containing TS."
  (span ts :month :timezone timezone))

(defun week-span (ts &key timezone)
  "Return (values start end) for the week containing TS."
  (span ts :week :timezone timezone))

(defun day-span (ts &key timezone)
  "Return (values start end) for the day containing TS."
  (span ts :day :timezone timezone))

(defmacro time-loop (for var &rest rest)
  "Datetime-aware loop macro. Supports from/to/by, from/by (unbounded), and in/by.
End is exclusive by default. Use :inclusive after the end form to include it.
Unbounded loops must terminate via loop clauses (repeat, until, while, return, etc.).
All standard LOOP clauses work after the by clause."
  (unless (sym= for "FOR")
    (error "time-loop: expected FOR after TIME-LOOP, got ~S" for))
  (multiple-value-bind (range-type start-form end-form inclusive-p by-and-body)
      (parse-range-spec rest)
    (multiple-value-bind (lt-unit step body-clauses)
        (parse-by-and-body by-and-body)
      (when (zerop step)
        (error "time-loop: step cannot be 0"))
      (let* ((cursor (gensym "CURSOR"))
             (end-var (gensym "END"))
             (step-form (if (eq lt-unit :week)
                            `(almighty-toki/local-time:timestamp+ ,cursor ,(* step 7) :day)
                            `(almighty-toki/local-time:timestamp+ ,cursor ,step ,lt-unit)))
             (comparator (cond
                           ((and (minusp step) inclusive-p) 'almighty-toki/local-time:timestamp>=)
                           ((minusp step) 'almighty-toki/local-time:timestamp>)
                           (inclusive-p 'almighty-toki/local-time:timestamp<=)
                           (t 'almighty-toki/local-time:timestamp<)))
             (loop-tail `(for ,var = (ensure-toki ,cursor)
                          ,@body-clauses
                          do (setf ,cursor ,step-form))))
        (ecase range-type
          (:from-to
           `(loop with ,cursor = ,start-form
                  with ,end-var = ,end-form
                  while (,comparator ,cursor ,end-var)
                  ,@loop-tail))
          (:from-unbounded
           `(loop with ,cursor = ,start-form
                  ,@loop-tail))
          (:in
           `(multiple-value-bind (,cursor ,end-var) ,start-form
              (loop while (,comparator ,cursor ,end-var)
                    ,@loop-tail))))))))

(defun sym= (sym name)
  "Return T if SYM is a symbol whose name matches NAME (case-insensitive)."
  (and (symbolp sym) (string-equal (symbol-name sym) name)))

(defun parse-range-spec (rest)
  "Parse from/to, from (unbounded), or in range specification positionally.
Returns (values type start end inclusive-p remaining)."
  (flet ((consume-inclusive-and-by (tail)
           (let ((inclusive-p (sym= (first tail) "INCLUSIVE")))
             (when inclusive-p (setf tail (cdr tail)))
             (unless (sym= (first tail) "BY")
               (error "time-loop: expected BY clause, got ~S" (first tail)))
             (values inclusive-p tail))))
    (cond
      ((sym= (first rest) "FROM")
       (let ((start (second rest))
             (cursor (cddr rest)))
         (cond
           ((sym= (first cursor) "TO")
            (multiple-value-bind (inclusive-p by-tail)
                (consume-inclusive-and-by (cddr cursor))
              (values :from-to start (second cursor) inclusive-p by-tail)))
           ((sym= (first cursor) "BY")
            (values :from-unbounded start nil nil cursor))
           (t
            (error "time-loop: expected TO or BY after FROM expression, got ~S"
                   (first cursor))))))
      ((sym= (first rest) "IN")
       (multiple-value-bind (inclusive-p by-tail)
           (consume-inclusive-and-by (cddr rest))
         (values :in (second rest) nil inclusive-p by-tail)))
      (t (error "time-loop: expected FROM or IN after variable")))))

(defun parse-by-and-body (by-args)
  "Parse BY unit [step] body-clauses. Returns (values lt-unit step body-clauses)."
  (let* ((lt-unit (normalize-unit (second by-args)))
         (after-unit (cddr by-args))
         (has-step (and after-unit (numberp (first after-unit)))))
    (values lt-unit
            (if has-step (first after-unit) 1)
            (if has-step (rest after-unit) after-unit))))

(defun normalize-unit (unit)
  "Convert plural keyword to local-time unit keyword."
  (case unit
    (:years :year)
    (:months :month)
    (:weeks :week)
    (:days :day)
    (:hours :hour)
    (:minutes :minute)
    (:seconds :sec)
    (otherwise unit)))
