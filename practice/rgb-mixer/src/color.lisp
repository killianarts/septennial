;;;; color.lisp --- RGB channels, with no AppKit code.
;;;;
;;;; Channels are integers 0 through 255. Nothing here touches the
;;;; window, so you can test it at the REPL without starting the event loop.

(defpackage #:rgb-mixer/color
  (:use #:cl)
  (:export #:clamp-channel
           #:channel-unit
           #:rgb-hex))

(in-package #:rgb-mixer/color)

(defun clamp-channel (value)
  "Return VALUE as an integer in 0..255."
  (let ((n (round value)))
    (cond ((< n 0) 0)
          ((> n 255) 255)
          (t n))))

(defun channel-unit (value)
  "Return VALUE mapped from 0..255 to 0.0d0..1.0d0.

AppKit colors take components in that unit interval."
  (/ (clamp-channel value) 255.0d0))

(defun rgb-hex (red green blue)
  "Return a #RRGGBB string for the three channels."
  (format nil "#~2,'0X~2,'0X~2,'0X"
          (clamp-channel red)
          (clamp-channel green)
          (clamp-channel blue)))
