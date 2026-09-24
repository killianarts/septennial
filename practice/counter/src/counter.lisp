(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "OBJC-SUPPORT"))

(defpackage #:counter
  (:use #:cl)
  (:export #:main
           #:on-main-thread
           #:call-on-main-thread))
(in-package #:counter)

(defvar *controller* nil)
(defvar *delegate* nil)

;; ** Almighty-Native-GUI: A Lispy MacOS GUI builder framework
;;; We need to make some sort of basic framework for working with GUIs. Its
;;; purpose is to make building GUIs in Lisp effortless--no need to learn ObjC
;;; or AppKit's API.

(defun parse-number (string)
  "Read a real number from STRING, or return NIL. Text-field values are acc"
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (when (plusp (length trimmed))
      (handler-case
          (let ((*read-eval* nil)
                (*read-default-float-format* 'double-float))
            (multiple-value-bind (value end) (read-from-string trimmed)
              (when (and (realp value) (>= end (length trimmed)))
                (float value 0d0))))
        (error () nil)))))

(defun field-integer (field)
  "Serialize a ObjC string to a Lisp string."
  (#/integerValue field))

(defun (setf field-integer) (field integer)
  (#/setIntegerValue: field (#/numberWithInt: ns:ns-number integer)))

(defun field-string (field)
  (objc:lisp-string-from-nsstring (#/stringValue field)))

(defun (setf field-string) (text field)
  (#/setStringValue: field (#/autorelease (objc:make-nsstring text))))



;; ** The Event Loop
;;;
;;; CCL runs your REPL, and files loaded with --load, in a thread called
;;; "listener".  The main thread is CCL's *INITIAL-PROCESS*, and it is idle.
;;; AppKit must run there.
;;;
;;;   START-EVENT-LOOP     hand the main thread to
;;;                        AppKit, then return to the listener
;;;   CALL-ON-MAIN-THREAD  run a function on the
;;;                        main thread once the event loop is going
;;;   ON-MAIN-THREAD       the same, as a body macro (no lambda at the
;;;                        call site).  The body is compiled so NSSize
;;;                        and NSRect arguments are passed correctly
;;;                        even from a Sly REPL.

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

(defmacro with-main-thread (&body body)
  "Evaluate BODY on the AppKit main thread and return its values.

Expands to CALL-ON-MAIN-THREAD with a compiled thunk, so you can
type AppKit calls at the REPL without wrapping a lambda.  COMPILE
is required: Sly's REPL uses EVAL, which does not run compiler-macros
that #/ needs in order to pass NSSize/NSRect by value."
  `(call-on-main-thread (compile nil (lambda () ,@body))))

(defvar *event-loop-started* nil)

(defun make-main-menu ()
  "A menu bar with an application menu holding Quit (Cmd-Q)."
  (let* ((menubar (make-instance 'ns:ns-menu))
         (app-item (make-instance 'ns:ns-menu-item))
         (app-menu (make-instance 'ns:ns-menu))
         (quit (#/initWithTitle:action:keyEquivalent:
                (#/alloc ns:ns-menu-item)
                #@"Quit Counter"
                (objc:@selector #/terminate:)
                #@"q")))
    (#/addItem: app-menu quit)
    (#/setSubmenu: app-item app-menu)
    (#/addItem: menubar app-item)
    menubar))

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

(defun development-image-p ()
  "True when a SLIME/Sly REPL is attached to this image."
  (or (member :slynk *features*)
      (member :swank *features*)))

;; ** AppKit
;;; AppKit isn't an MVC framework, but it encourages users to use MVC for their
;;; projects.

;; ** Models
;;; Models are where the "business logic" lives.

;; ** Views
;;; Views are what the user sees--text fields, buttons, etc.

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

(defun make-button (title x y width height controller action)
  (let ((button (make-instance 'ns:ns-button :with-frame (rect x y width height))))
    (#/setTitle: button (#/autorelease (objc:make-nsstring title)))
    (#/setBezelStyle: button #+arm64-target #$NSBezelStyleRounded
                             #-arm64-target #$NSRoundedBezelStyle)
    (#/setTarget: button controller)
    (#/setAction: button action)
    button))

;; ** Controllers
;;; Controllers are between the two--they "own" the views

(defclass counter (ns:ns-object)
  ((count-field :initarg :count-field :accessor counter-count-field :initform nil)
   (increment-button :initarg :increment-button :accessor counter-increment-button :initform nil)
   (decrement-button :initarg :decrement-button :accessor counter-decrement-button :initform nil))
  (:metaclass ns:+ns-object))

;; ** Cocoa Actions
;;; A Cocoa action is a message plus an argument: What are 
;; (objc:defmethod (#/incrementCount: :void) ((self counter))
;;   (let* ((count-field (counter-count-field self))
;;          (incremented (make-label (+1 (parse-number (field-integer count-field))))))
;;     incremented))

;; ** Delegate
;;; Delegates are some ObjC thing I don't get.
(defclass counter-app-delegate (ns:ns-object)
  ((quit-on-close :initarg :quit-on-close :initform t :reader quit-on-close))
  (:metaclass ns:+ns-object))

(defvar *window* nil)
(defvar *content* nil)

(defparameter *window-x* 0)
(defparameter *window-y* 0)
(defparameter *window-width* 420)
(defparameter *window-height* 160)
(defparameter *padding-x* 20)
(defparameter *padding-y* 10)

(defvar *count-field* nil)

;;; Can I change the content size without crashing?
;;; No, this crashes the lisp process.
#+nil
(#/setContentSize: *window* (ns:make-ns-size 420 100))

;;; Crashes
#+nil
(ns:with-ns-size (size 500 200)
  (#/setContentSize: *window* size))

#+nil
(with-main-thread
  (ns:with-ns-size (size *window-width* *window-height*)
    (#/setContentSize: *window* size)))

#+nil
(with-main-thread
  (#/setTitle: *window* #@ "Almighty Counter"))

(defun set-content-size (window width height)
  "Set WINDOW's content size. Must run on the main thread."
  (let* ((frame (#/frame window))
         (content (#/contentRectForFrameRect: window frame))
         (old-h (ns:ns-rect-height content))
         (new-h (float height 0d0)))
    (setf (ns:ns-rect-width content) (float width 0d0)
          (ns:ns-rect-height content) new-h)
    ;; Keep the title bar where it is (origin is bottom-left).
    (decf (ns:ns-rect-y content) (- new-h old-h))
    (#/setFrame:display: window
                         (#/frameRectForContentRect: window content)
                         t)))

(defun show-window ()
  (let* (;; (controller (make-instance 'counter))
         (window (make-instance 'ns:ns-window
                                :with-content-rect (ns:make-ns-rect *window-x*
                                                                    *window-y*
                                                                    *window-width*
                                                                    *window-height*)
                                :style-mask (logior #$NSWindowStyleMaskTitled
                                                    #$NSWindowStyleMaskClosable
                                                    #$NSWindowStyleMaskMiniaturizable)
                                :backing #$NSBackingStoreBuffered
                                :defer nil))
         (content (#/contentView window))
         (count-field (make-label "0" *padding-x* (/ *window-height* 2)
                                  (- (/ *window-width* 2) *padding-x*)
                                  16)))
    (setf *window* window
          *content* content
          *count-field* count-field)
    (dolist (view (list count-field))
      (#/addSubview: content view)
      (#/release view))
    (#/setTitle: window #@"Almighty Counter")
    (#/center window)
    (#/makeKeyAndOrderFront: window nil)
    window))

#+nil
(with-main-thread
  (#/addSubview: *content* (make-button "dude" )))


(defun main (&key (quit-on-close (not (development-image-p))))
  (cond (*event-loop-started*
         (call-on-main-thread #'show-window))
        (t
         (setf *delegate* (make-instance 'counter-app-delegate
                                         :quit-on-close quit-on-close))
         (start-event-loop #'show-window))))
