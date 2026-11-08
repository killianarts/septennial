;;;; converter.lisp --- Fahrenheit / Celsius converter using Clozure CL's
;;;; Objective-C bridge.
;;;;
;;;; The same app as practice/converter, without cl-nextstep.  CCL can talk to
;;;; AppKit by itself: it reads Apple's headers from its interface database
;;;; (darwin-arm64-headers or darwin-x86-headers64) and adds reader syntax for
;;;; Objective-C.
;;;;
;;;;   (#/setTitle: window #@"Converter")   send setTitle: to WINDOW
;;;;   #/convertFToC:                         a selector, used like a function
;;;;   #@"text"                               a literal NSString
;;;;   #$NSBackingStoreBuffered               a constant from the headers
;;;;   (#_NSBeep)                             call a C function from the headers
;;;;   ns:ns-window                           the NSWindow class, as a CLOS class
;;;;
;;;; Run from the shell with `make run` (native arm64) or `make run-x86`.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "OBJC-SUPPORT"))

(defpackage #:ccl-converter
  (:use #:cl)
  (:export #:main))

(in-package #:ccl-converter)

;;; Conversion math: plain Lisp, as in the cl-nextstep version.

(defun fahrenheit-to-celsius (fahrenheit)
  (* (- fahrenheit 32) 5/9))

(defun celsius-to-fahrenheit (celsius)
  (+ (* celsius 9/5) 32))

(defun parse-number (string)
  "Read a real number from STRING, or return NIL."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (when (plusp (length trimmed))
      (handler-case
          (let ((*read-eval* nil)
                (*read-default-float-format* 'double-float))
            (multiple-value-bind (value end) (read-from-string trimmed)
              (when (and (realp value) (>= end (length trimmed)))
                (float value 0d0))))
        (error () nil)))))

(defun format-temperature (value)
  "Format VALUE rounded to two decimal places."
  (let ((rounded (/ (round (* (float value 0d0) 100d0)) 100d0)))
    (if (= rounded (fround rounded))
        (format nil "~D" (truncate (fround rounded)))
        (format nil "~,2F" rounded))))

;;; Constant names.  Each CCL port ships its own copy of Apple's headers.
;;; The x86-64 database (CCL 1.12/1.13) predates Apple's 2016 renames and has
;;; only the old names; the arm64 database has only the new ones.
;;; #+arm64-target picks the right one when the file is read.

(defconstant +window-style+
  #+arm64-target (logior #$NSWindowStyleMaskTitled
                         #$NSWindowStyleMaskClosable
                         #$NSWindowStyleMaskMiniaturizable)
  #-arm64-target (logior #$NSTitledWindowMask
                         #$NSClosableWindowMask
                         #$NSMiniaturizableWindowMask))

;;; String helpers.  #@"..." only works for literal strings; strings built at
;;; run time go through MAKE-NSSTRING, which returns an object you own.

(defun field-string (field)
  (objc:lisp-string-from-nsstring (#/stringValue field)))

(defun (setf field-string) (text field)
  (#/setStringValue: field (#/autorelease (objc:make-nsstring text)))
  text)

;;; The controller.
;;;
;;; In cl-nextstep, every widget's target was LispApplication, and
;;; set-widget-action looked up a Lisp function in a hash table.  Here we
;;; define our own Objective-C class.  DEFCLASS with the +NS-OBJECT metaclass
;;; registers a real Objective-C class, and Lisp slots work as usual.

(defclass converter-controller (ns:ns-object)
  ((fahrenheit-field :accessor fahrenheit-field)
   (celsius-field :accessor celsius-field))
  (:metaclass ns:+ns-object))

;;; OBJC:DEFMETHOD defines an Objective-C method.  The button's action is the
;;; selector #/convertFToC:, and the button's target is the controller.
;;; Redefine the method at a REPL and the next click uses the new body.

(objc:defmethod (#/convertFToC: :void) ((self converter-controller) sender)
  (declare (ignore sender))
  (let ((n (parse-number (field-string (fahrenheit-field self)))))
    (if n
        (setf (field-string (celsius-field self))
              (format-temperature (fahrenheit-to-celsius n)))
        (#_NSBeep))))

(objc:defmethod (#/convertCToF: :void) ((self converter-controller) sender)
  (declare (ignore sender))
  (let ((n (parse-number (field-string (celsius-field self)))))
    (if n
        (setf (field-string (fahrenheit-field self))
              (format-temperature (celsius-to-fahrenheit n)))
        (#_NSBeep))))

;;; The application delegate decides whether closing the window quits.
;;; cl-nextstep's LispApplication was its own delegate; here we write one.

(defclass converter-app-delegate (ns:ns-object)
  ((quit-on-close :initarg :quit-on-close :initform t :reader quit-on-close))
  (:metaclass ns:+ns-object))

(objc:defmethod (#/applicationShouldTerminateAfterLastWindowClosed: :<BOOL>)
    ((self converter-app-delegate) app)
  (declare (ignore app))
  (quit-on-close self))

;;; Widgets.  MAKE-INSTANCE with :WITH-FRAME calls -initWithFrame:.

(defun rect (x y width height)
  (ns:make-ns-rect x y width height))

(defun make-label (text x y width height)
  (let ((label (make-instance 'ns:ns-text-field :with-frame (rect x y width height))))
    (setf (field-string label) text)
    (#/setBezeled: label nil)
    (#/setDrawsBackground: label nil)
    (#/setEditable: label nil)
    (#/setSelectable: label nil)
    label))

(defun make-input (text x y width height controller action)
  (let ((field (make-instance 'ns:ns-text-field :with-frame (rect x y width height))))
    (setf (field-string field) text)
    (#/setAlignment: field #+arm64-target #$NSTextAlignmentRight
                           #-arm64-target #$NSRightTextAlignment)
    (#/setTarget: field controller)
    (#/setAction: field action)
    field))

(defun make-button (title x y width height controller action)
  (let ((button (make-instance 'ns:ns-button :with-frame (rect x y width height))))
    (#/setTitle: button (#/autorelease (objc:make-nsstring title)))
    (#/setBezelStyle: button #+arm64-target #$NSBezelStyleRounded
                             #-arm64-target #$NSRoundedBezelStyle)
    (#/setTarget: button controller)
    (#/setAction: button action)
    button))
#+nil
(make-instance 'ns:ns-button :with-frame (ns:make-ns-rect 0 0 30 10))

(defun make-main-menu ()
  "A menu bar with an application menu holding Quit (Cmd-Q)."
  (let* ((menubar (make-instance 'ns:ns-menu))
         (app-item (make-instance 'ns:ns-menu-item))
         (app-menu (make-instance 'ns:ns-menu))
         (quit (#/initWithTitle:action:keyEquivalent:
                (#/alloc ns:ns-menu-item)
                #@"Quit Converter"
                (objc:@selector #/terminate:)
                #@"q")))
    (#/addItem: app-menu quit)
    (#/setSubmenu: app-item app-menu)
    (#/addItem: menubar app-item)
    ))

;;; Keep the controller and delegate alive: target and delegate references
;;; are weak.

(defvar *controller* nil)
(defvar *delegate* nil)

(defun show-window ()
  (let* ((controller (setf *controller* (make-instance 'converter-controller)))
         (window (make-instance 'ns:ns-window
                                :with-content-rect (rect 0 0 420 160)
                                :style-mask +window-style+
                                :backing #$NSBackingStoreBuffered
                                :defer nil))
         (content (#/contentView window))
         (f-to-c (objc:@selector #/convertFToC:))
         (c-to-f (objc:@selector #/convertCToF:))
         (f-field (make-input "32" 140 104 260 24 controller f-to-c))
         (c-field (make-input "0" 140 68 260 24 controller c-to-f)))
    (setf (fahrenheit-field controller) f-field
          (celsius-field controller) c-field)
    (#/setTitle: window #@"Converter")
    (dolist (view (list (make-label "Fahrenheit" 20 104 110 24)
                        f-field
                        (make-label "Celsius" 20 68 110 24)
                        c-field
                        (make-button "F → C" 104 20 100 32 controller f-to-c)
                        (make-button "C → F" 216 20 100 32 controller c-to-f)))
      ;; addSubview: retains the view, so release our reference.
      (#/addSubview: content view)
      (#/release view))
    (#/center window)
    (#/makeKeyAndOrderFront: window nil)
    (#/makeFirstResponder: window f-field)
    window))

;;; Threads.
;;;
;;; CCL runs your REPL, and files loaded with --load, in a thread called
;;; "listener".  The main thread is CCL's *INITIAL-PROCESS*, and it is idle.
;;; AppKit must run there.  This is the same situation as Sly with
;;; cl-nextstep, and the same two tools solve it:
;;;
;;;   START-EVENT-LOOP     like ns:start-event-loop: hand the main thread to
;;;                        AppKit, then return to the listener
;;;   CALL-ON-MAIN-THREAD  like ns:with-event-loop: run a function on the
;;;                        main thread once the event loop is going

(defclass main-thread-caller (ns:ns-object)
  ()
  (:metaclass ns:+ns-object))

(defvar *main-thread-caller* nil)
(defvar *thunks* (ccl::make-id-map)
  "Functions waiting to run on the main thread, keyed by integer id.")

(objc:defmethod (#/callThunk: :void) ((self main-thread-caller) id)
  (funcall (ccl::id-map-free-object *thunks* (#/intValue id))))

(defun call-on-main-thread (function &key (wait t))
  "Run FUNCTION on the main thread.  With WAIT, return its values."
  (if (#/isMainThread ns:ns-thread)
      (funcall function)
      (let* ((values '())
             (id (ccl::assign-id-map-id
                  *thunks*
                  (lambda ()
                    (setf values (multiple-value-list (funcall function)))))))
        ;; Objective-C can't hold a Lisp closure, so pass its id as an
        ;; NSNumber.  performSelectorOnMainThread: queues the message on the
        ;; main run loop, like dispatch_async_f in cl-nextstep.
        (#/performSelectorOnMainThread:withObject:waitUntilDone:
         *main-thread-caller*
         (objc:@selector #/callThunk:)
         (#/numberWithInt: ns:ns-number id)
         wait)
        (values-list values))))

(defvar *event-loop-started* nil)

(defun start-event-loop (startup)
  "Make the initial process run AppKit.  STARTUP runs there first."
  (setf *main-thread-caller* (make-instance 'main-thread-caller)
        *event-loop-started* t)
  (ccl:process-interrupt
   ccl::*initial-process*
   (lambda ()
     ;; Replace the initial process's top-level function and restart it, so
     ;; the event loop does not run inside an interrupt handler.  CCL's own
     ;; IDE starts this way (cocoa-ide/cocoa-window.lisp).
     (ccl::%set-toplevel
      (lambda ()
        (objc:with-autorelease-pool
          (let ((app (#/sharedApplication ns:ns-application)))
            (#/setActivationPolicy: app #$NSApplicationActivationPolicyRegular)
            (#/setMainMenu: app (make-main-menu))
            (#/setDelegate: app *delegate*)
            (funcall startup)
            (#/activateIgnoringOtherApps: app t)
            ;; Blocks until the app terminates, as [NSApp run] does in
            ;; cl-nextstep.
            (#/run app)))))
     (ccl:toplevel))))

(defun main (&key (quit-on-close t))
  "Open the converter window.

The first call starts AppKit on the main thread and returns.  Later calls
open another window.  From a REPL, pass :QUIT-ON-CLOSE NIL to keep Lisp
running after you close the window."
  (cond (*event-loop-started*
         (call-on-main-thread #'show-window))
        (t
         (setf *delegate* (make-instance 'converter-app-delegate
                                         :quit-on-close quit-on-close))
         (start-event-loop #'show-window)))
  (values))
