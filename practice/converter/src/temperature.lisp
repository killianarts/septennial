;;;; temperature.lisp --- Fahrenheit and Celsius conversion.

(defpackage #:converter/temperature
  (:use #:cl)
  (:export #:fahrenheit-to-celsius
           #:celsius-to-fahrenheit))

(in-package #:converter/temperature)

(defun fahrenheit-to-celsius (fahrenheit)
  "Return FAHRENHEIT expressed in Celsius.

The formula is (F - 32) * 5/9."
  (* (- fahrenheit 32) 5/9))

(defun celsius-to-fahrenheit (celsius)
  "Return CELSIUS expressed in Fahrenheit.

The formula is (C * 9/5) + 32."
  (+ (* celsius 9/5) 32))
