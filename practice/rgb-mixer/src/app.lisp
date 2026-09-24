;;;; app.lisp --- Native RGB mixer: three sliders and a color swatch.

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-posix))

(defpackage #:rgb-mixer
  (:use #:cl)
  (:local-nicknames (#:ns #:cl-nextstep)
                    (#:color #:rgb-mixer/color)
                    (#:cffi #:cffi))
  (:export #:main #:toplevel #:set-rgb))

(in-package #:rgb-mixer)

;;; App fields being dynamic means we can access them when the app is running in
;;; development.
(defvar *event-loop-started* nil)
(defvar *red-slider* nil)
(defvar *green-slider* nil)
(defvar *blue-slider* nil)
(defvar *red-value* nil)
(defvar *green-value* nil)
(defvar *blue-value* nil)
(defvar *hex-label* nil)
(defvar *swatch* nil)

;;; AppKit uses a bottom-left origin for view frames.
(defparameter *window-width* 520)
(defparameter *window-height* 220)
(defparameter *margin* 20)
(defparameter *label-width* 52)
(defparameter *value-width* 40)
(defparameter *row-height* 24)
(defparameter *row-gap* 20)
(defparameter *swatch-width* 150)
(defparameter *default-red* 200)
(defparameter *default-green* 80)
(defparameter *default-blue* 40)

(defun field-string (field)
  (ns:ns-string-to-lisp (ns:objc field "stringValue" :pointer)))

(defun (setf field-string) (text field)
  (ns:objc field "setStringValue:"
           :pointer (ns:autorelease (ns:make-ns-string text)))
  text)

(defun require-widget (widget name)
  (unless widget
    (error "~A is nil. This image has no live widget for that name. ~
            Open a window with (rgb-mixer:main) so the reference is stored, ~
            then retry."
           name))
  widget)

(defun make-label (text x y width height &key (align 0))
  (let ((label (make-instance 'ns:text-field
                              :x x :y y :w width :h height
                              :editable nil
                              :text text)))
    (ns:objc label "setBezeled:" :bool nil)
    (ns:objc label "setDrawsBackground:" :bool nil)
    (ns:objc label "setSelectable:" :bool nil)
    (ns:objc label "setAlignment:" :long align)
    label))

(defun make-value-label (text x y width height)
  ;; Right-aligned so 8, 80, and 255 share a column.
  (make-label text x y width height :align 1))

(defun make-hex-label (text x y width height)
  (let ((label (make-label text x y width height :align 0)))
    (ns:objc label "setSelectable:" :bool t)
    (ns:objc label "setFont:" :pointer
             (ns:objc "NSFont" "userFixedPitchFontOfSize:" :double 13d0 :pointer))
    label))

(defun make-slider (x y width height &key action (value 0) color)
  ;; NSSlider defaults to 0..1, so set the 0..255 range before the value.
  (let ((slider (make-instance 'ns:slider
                               :x x :y y :w width :h height
                               :action action
                               :color color)))
    (ns:objc slider "setMinValue:" :double 0d0)
    (ns:objc slider "setMaxValue:" :double 255d0)
    (ns:objc slider "setContinuous:" :bool t)
    (ns:objc slider "setIntValue:" :int (color:clamp-channel value))
    slider))

(defun make-swatch (x y width height)
  ;; NSBoxCustom draws fillColor. Title is off so the box is a rectangle.
  (let ((box (ns:objc (ns:alloc "NSBox") "initWithFrame:"
                      (:struct ns:rect) (ns:rect x y width height)
                      :pointer)))
    (ns:objc box "setBoxType:" :unsigned-long 4)      ; NSBoxCustom
    (ns:objc box "setTitlePosition:" :unsigned-long 0) ; NSNoTitle
    (ns:objc box "setBorderType:" :unsigned-long 1)    ; NSLineBorder
    (ns:objc box "setBorderWidth:" :double 1d0)
    (ns:objc box "setContentViewMargins:" (:struct ns:size) (ns:size 0d0 0d0))
    (ns:objc box "setBorderColor:" :pointer
             (ns:color :r 0.45 :g 0.45 :b 0.45 :a 1.0))
    box))

(defun slider-channel (slider)
  (color:clamp-channel (ns:objc slider "intValue" :int)))

(defun set-swatch-color (swatch red green blue)
  (ns:objc swatch "setFillColor:" :pointer
           (ns:color :r (color:channel-unit red)
                     :g (color:channel-unit green)
                     :b (color:channel-unit blue)
                     :a 1.0))
  (ns:objc swatch "setNeedsDisplay:" :bool t)
  swatch)

(defun update-mix (&optional sender)
  "Read the three sliders and refresh the swatch, values, and hex label."
  (declare (ignore sender))
  (let ((red (slider-channel *red-slider*))
        (green (slider-channel *green-slider*))
        (blue (slider-channel *blue-slider*)))
    (setf (field-string *red-value*) (format nil "~3D" red)
          (field-string *green-value*) (format nil "~3D" green)
          (field-string *blue-value*) (format nil "~3D" blue)
          (field-string *hex-label*) (color:rgb-hex red green blue))
    (set-swatch-color *swatch* red green blue)
    (values red green blue)))

(defun set-rgb (red green blue)
  "Set the live sliders and refresh the swatch. Safe to call from Sly."
  (ns:with-event-loop ()
    (require-widget *red-slider* '*red-slider*)
    (ns:objc *red-slider* "setIntValue:" :int (color:clamp-channel red))
    (ns:objc *green-slider* "setIntValue:" :int (color:clamp-channel green))
    (ns:objc *blue-slider* "setIntValue:" :int (color:clamp-channel blue))
    (update-mix))
  (values red green blue))

#+nil
(set-rgb 0 128 255)

(defun development-image-p ()
  "True when a SLIME/Sly REPL is attached to this image."
  (or (member :slynk *features*)
      (member :swank *features*)))

(defun forget-widgets ()
  "Drop Lisp references to AppKit widgets after the window closes."
  (setf *red-slider* nil
        *green-slider* nil
        *blue-slider* nil
        *red-value* nil
        *green-value* nil
        *blue-value* nil
        *hex-label* nil
        *swatch* nil))

(defun window-closed (&key quit-on-close)
  (forget-widgets)
  (when quit-on-close
    (ns:quit)))

(defun show-window (&key quit-on-close)
  "Create the mixer window and show it."
  (let* ((win (make-instance 'ns:window
                             :title "RGB Mixer"
                             :w *window-width*
                             :h *window-height*
                             :resizable nil
                             :close-fn (lambda ()
                                         (window-closed
                                          :quit-on-close quit-on-close))))
         (swatch-x (- *window-width* *margin* *swatch-width*))
         (swatch-height (- *window-height* (* 2 *margin*)))
         (value-x (- swatch-x 10 *value-width*))
         (slider-x (+ *margin* *label-width* 8))
         (slider-width (- value-x slider-x 8))
         (red-y (- *window-height* *margin* *row-height*))
         (green-y (- red-y *row-height* *row-gap*))
         (blue-y (- green-y *row-height* *row-gap*))
         (hex-y *margin*)
         (red-label (make-label "Red" *margin* red-y
                                *label-width* *row-height*))
         (green-label (make-label "Green" *margin* green-y
                                  *label-width* *row-height*))
         (blue-label (make-label "Blue" *margin* blue-y
                                 *label-width* *row-height*))
         (red-value (make-value-label "200" value-x red-y
                                      *value-width* *row-height*))
         (green-value (make-value-label " 80" value-x green-y
                                        *value-width* *row-height*))
         (blue-value (make-value-label " 40" value-x blue-y
                                       *value-width* *row-height*))
         (hex-label (make-hex-label "#C85028" *margin* hex-y
                                    (- value-x *margin*) *row-height*))
         (red-slider (make-slider slider-x red-y slider-width *row-height*
                                  :action 'update-mix
                                  :value *default-red*
                                  :color (ns:color :r 0.85 :g 0.15 :b 0.12)))
         (green-slider (make-slider slider-x green-y slider-width *row-height*
                                    :action 'update-mix
                                    :value *default-green*
                                    :color (ns:color :r 0.15 :g 0.7 :b 0.2)))
         (blue-slider (make-slider slider-x blue-y slider-width *row-height*
                                   :action 'update-mix
                                   :value *default-blue*
                                   :color (ns:color :r 0.15 :g 0.35 :b 0.9)))
         (swatch (make-swatch swatch-x *margin* *swatch-width* swatch-height)))
    (setf *red-slider* red-slider
          *green-slider* green-slider
          *blue-slider* blue-slider
          *red-value* red-value
          *green-value* green-value
          *blue-value* blue-value
          *hex-label* hex-label
          *swatch* swatch)
    (ns:objc red-slider "setNextKeyView:" :pointer (ns::cocoa-ref green-slider))
    (ns:objc green-slider "setNextKeyView:" :pointer (ns::cocoa-ref blue-slider))
    (ns:objc blue-slider "setNextKeyView:" :pointer (ns::cocoa-ref red-slider))
    (ns:add-subviews (ns:content-view win)
                     red-label green-label blue-label
                     red-slider green-slider blue-slider
                     red-value green-value blue-value
                     hex-label swatch)
    (update-mix)
    (ns:objc win "center")
    (ns:window-show win)
    (ns:objc win "makeFirstResponder:" :pointer (ns::cocoa-ref red-slider))
    win))

(defun main (&key (quit-on-close (not (development-image-p))))
  "Open the mixer window and run the AppKit event loop.

QUIT-ON-CLOSE defaults to NIL when Slynk or Swank is loaded, so closing
the window leaves the REPL alive.  The dumped executable and `make run`
pass T, so closing the window ends the process.

From a SLIME/Sly REPL the first call hijacks the process main thread,
then returns; later calls just open another window."
  (flet ((open-it ()
           (show-window :quit-on-close quit-on-close)))
    (if *event-loop-started*
        (ns:with-event-loop ()
          (open-it))
        (progn
          (setf ns:*startup-hooks*
                (append ns:*startup-hooks* (list #'open-it)))
          (setf *event-loop-started* t)
          (ns:start-event-loop))))
  (values))

(defun runtime-directory ()
  "Directory containing this executable (the .app MacOS folder when bundled)."
  (uiop:pathname-directory-pathname
   (or #+sbcl sb-ext:*runtime-pathname*
       (uiop:argv0)
       *default-pathname-defaults*)))

(defun ensure-bundled-dylib ()
  "Load libcl-nextstep.dylib from next to the executable if present."
  (let ((dylib (merge-pathnames "libcl-nextstep.dylib" (runtime-directory))))
    (when (probe-file dylib)
      (pushnew (runtime-directory) cffi:*foreign-library-directories*
               :test #'equal)
      (cffi:load-foreign-library (uiop:native-namestring dylib)))))

(defun toplevel ()
  "Entry point for a dumped executable."
  #+sbcl (sb-ext:disable-debugger)
  (let ((exe (or #+sbcl sb-ext:*runtime-pathname*
                 (uiop:argv0))))
    (when exe
      #+sbcl (sb-posix:setenv "CFProcessPath" (uiop:native-namestring exe) 1)))
  (ensure-bundled-dylib)
  (main :quit-on-close t)
  (uiop:quit 0))
