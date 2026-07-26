(defpackage #:cl-hebcal
  (:use :cl)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:cl-hebcal)

(defparameter *ts* (lt:parse-timestring "2024-11-10"))
