(cl:in-package :cl-user)

(fiasco:define-test-package #:almighty-toki/t/local-time
  (:use #:common-lisp
        #:alexandria
        #:fiasco
        #:almighty-toki/local-time))

(in-package #:almighty-toki/t/local-time)

(almighty-toki/local-time::reread-timezone-repository)
