;;;; app.lisp --- Native Fahrenheit / Celsius converter.

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-posix))

(defpackage #:converter
  (:use #:cl)
  (:local-nicknames (#:ns #:cl-nextstep)
                    (#:temp #:converter/temperature)
                    (#:cffi #:cffi))
  (:export #:main #:toplevel #:set-fahrenheit-label #:set-celsius-label))

(in-package #:converter)

;;; App fields being dynamic means we can access them when the app is running in
;;; development.
(defvar *event-loop-started* nil)
(defvar *fahrenheit-field* nil)
(defvar *celsius-field* nil)
(defvar *fahrenheit-label* nil)
(defvar *celsius-label* nil)
(defvar *updating-fields* nil)

;;; AppKit uses a bottom-left origin for view frames.
(defparameter *window-width* 420)
(defparameter *window-height* 160)
(defparameter *margin* 20)
(defparameter *label-width* 110)
(defparameter *row-height* 24)
(defparameter *button-width* 100)
(defparameter *button-height* 32)
(defparameter *button-gap* 12)

(defun parse-number (string)
  "Read a real number from STRING, or return NIL."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (when (plusp (length trimmed))
      (handler-case
          (let* ((*read-eval* nil)
                 (*read-default-float-format* 'double-float))
            (multiple-value-bind (value end)
                (read-from-string trimmed)
              (when (and (realp value)
                         (>= end (length trimmed)))
                (float value 0d0))))
        (error () nil)))))

(defun format-temperature (value)
  "Format VALUE for a temperature field, rounded to two decimal places."
  (let ((rounded (/ (round (* (float value 0d0) 100d0)) 100d0)))
    (if (= rounded (fround rounded))
        (format nil "~D" (truncate (fround rounded)))
        (format nil "~,2F" rounded))))

;;; When the app is run via
(defun field-string (field)
  (ns:ns-string-to-lisp (ns:objc field "stringValue" :pointer)))

(defun (setf field-string) (text field)
  (ns:objc field "setStringValue:"
           :pointer (ns:autorelease (ns:make-ns-string text)))
  text)

(defun require-widget (widget name)
  (unless widget
    (error "~A is nil. This image has no live widget for that name. ~
            Open a window with (converter:main) so the reference is stored, ~
            then retry."
           name))
  widget)

(defun set-fahrenheit-label (text)
  "Set the Fahrenheit label on the live window. Safe to call from Sly."
  (ns:with-event-loop ()
    (setf (field-string (require-widget *fahrenheit-label* '*fahrenheit-label*))
          text))
  text)

#+nil
(set-fahrenheit-label "Fahrenheit")

(defun set-celsius-label (text)
  "Set the Celsius label on the live window. Safe to call from Sly."
  (ns:with-event-loop ()
    (setf (field-string (require-widget *celsius-label* '*celsius-label*))
          text))
  text)

#+nil
(set-celsius-label "Celsius")

(defun beep ()
  (cffi:foreign-funcall "NSBeep" :void))

(defun set-widget-action (widget action)
  "Call ACTION with the AppKit sender when the user activates WIDGET."
  (let ((ref (ns::cocoa-ref widget)))
    (setf (gethash (cffi:pointer-address ref) ns::*widget-id-map*) action)
    (ns:objc widget "setTarget:"
             :pointer (ns:objc "LispApplication" "sharedApplication" :pointer))
    (ns:objc widget "setAction:" :pointer (ns:sel "lispWidgetHandle:"))
    widget))

(defun make-label (text x y width height)
  (let ((label (make-instance 'ns:text-field
                              :x x :y y :w width :h height
                              :editable nil
                              :text text)))
    (ns:objc label "setBezeled:" :bool nil)
    (ns:objc label "setDrawsBackground:" :bool nil)
    (ns:objc label "setSelectable:" :bool nil)
    (ns:objc label "setAlignment:" :long 0)
    label))

(defun make-input (text x y width height)
  (let ((field (make-instance 'ns:text-field
                              :x x :y y :w width :h height
                              :editable t
                              :text text)))
    (ns:objc field "setAlignment:" :long 2)
    (ns:objc field "setUsesSingleLineMode:" :bool t)
    field))

(defun make-button (title x y width height)
  (make-instance 'ns:button
                 :x x :y y :w width :h height
                 :title title))

(defun sender-is-widget-p (sender widget)
  (and sender widget
       (= (cffi:pointer-address sender)
          (cffi:pointer-address (ns::cocoa-ref widget)))))

(defun convert-f-to-c (sender)
  (when *updating-fields*
    (return-from convert-f-to-c))
  (let ((n (parse-number (field-string *fahrenheit-field*))))
    (cond (n
           (let ((*updating-fields* t))
             (setf (field-string *celsius-field*)
                   (format-temperature (temp:fahrenheit-to-celsius n)))))
          ((not (sender-is-widget-p sender *fahrenheit-field*))
           (beep)))))

(defun convert-c-to-f (sender)
  (when *updating-fields*
    (return-from convert-c-to-f))
  (let ((n (parse-number (field-string *celsius-field*))))
    (cond (n
           (let ((*updating-fields* t))
             (setf (field-string *fahrenheit-field*)
                   (format-temperature (temp:celsius-to-fahrenheit n)))))
          ((not (sender-is-widget-p sender *celsius-field*))
           (beep)))))

(defun development-image-p ()
  "True when a SLIME/Sly REPL is attached to this image."
  (or (member :slynk *features*)
      (member :swank *features*)))

(defun forget-widgets ()
  "Drop Lisp references to AppKit widgets after the window closes."
  (setf *fahrenheit-field* nil
        *celsius-field* nil
        *fahrenheit-label* nil
        *celsius-label* nil))

(defun window-closed (&key quit-on-close)
  (forget-widgets)
  (when quit-on-close
    (ns:quit)))

(defun show-window (&key quit-on-close)
  "Create the converter window and show it."
  (let* ((win (make-instance 'ns:window
                             :title "Converter"
                             :w *window-width*
                             :h *window-height*
                             :resizable nil
                             :close-fn (lambda ()
                                         (window-closed
                                          :quit-on-close quit-on-close))))
         (field-x (+ *margin* *label-width* 10))
         (field-width (- *window-width* field-x *margin*))
         (celsius-y (+ *margin* *button-height* 16))
         (fahrenheit-y (+ celsius-y *row-height* 12))
         (buttons-width (+ (* 2 *button-width*) *button-gap*))
         (button-x (floor (- *window-width* buttons-width) 2))
         (f-label (make-label "Fahrenheit" *margin* fahrenheit-y
                              *label-width* *row-height*))
         (f-field (make-input "32" field-x fahrenheit-y
                              field-width *row-height*))
         (c-label (make-label "Celsius" *margin* celsius-y
                              *label-width* *row-height*))
         (c-field (make-input "0" field-x celsius-y
                              field-width *row-height*))
         (f-to-c (make-button "F → C"
                              button-x *margin*
                              *button-width* *button-height*))
         (c-to-f (make-button "C → F"
                              (+ button-x *button-width* *button-gap*) *margin*
                              *button-width* *button-height*)))
    (setf *fahrenheit-label* f-label
          *celsius-label* c-label
          *fahrenheit-field* f-field
          *celsius-field* c-field)
    (set-widget-action f-to-c 'convert-f-to-c)
    (set-widget-action c-to-f 'convert-c-to-f)
    (set-widget-action f-field 'convert-f-to-c)
    (set-widget-action c-field 'convert-c-to-f)
    (ns:watch-text-change f-field)
    (ns:watch-text-change c-field)
    (ns:objc f-field "setNextKeyView:" :pointer (ns::cocoa-ref c-field))
    (ns:objc c-field "setNextKeyView:" :pointer (ns::cocoa-ref f-to-c))
    (ns:objc f-to-c "setNextKeyView:" :pointer (ns::cocoa-ref c-to-f))
    (ns:objc c-to-f "setNextKeyView:" :pointer (ns::cocoa-ref f-field))
    (ns:add-subviews (ns:content-view win)
                     f-label f-field c-label c-field f-to-c c-to-f)
    (ns:objc win "center")
    (ns:window-show win)
    (ns:objc win "makeFirstResponder:" :pointer (ns::cocoa-ref f-field))
    win))

(defun main (&key (quit-on-close (not (development-image-p))))
  "Open the converter window and run the AppKit event loop.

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
