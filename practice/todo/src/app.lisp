;;;; app.lisp --- Native to-do list.

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-posix))

(defpackage #:todo
  (:use #:cl #:todo/items)
  (:local-nicknames (#:ns #:cl-nextstep)
                    (#:cffi #:cffi))
  (:export #:main #:toplevel #:add-todo #:*items*))

(in-package #:todo)

;;; The list lives in the image, not in the window. Close the window, reopen it
;;; with (todo:main), and the items are still there.
(defvar *items* '())

;;; App widgets being dynamic means we can access them when the app is running
;;; in development.
(defvar *event-loop-started* nil)
(defvar *new-item-field* nil)
(defvar *table-view* nil)
(defvar *status-label* nil)
(defvar *data-source* nil)

;;; AppKit uses a bottom-left origin for view frames.
(defparameter *window-width* 420)
(defparameter *window-height* 480)
(defparameter *margin* 20)
(defparameter *row-height* 24)
(defparameter *button-width* 80)
(defparameter *button-height* 32)
(defparameter *gap* 12)
(defparameter *done-column-width* 44)

;;; NSTextAlignment values differ between Intel and Apple Silicon.
(defconstant +align-right+ #+arm64 2 #-arm64 1)
(defconstant +button-type-switch+ 3)
(defconstant +bezel-border+ 2)

;;; Widget helpers, the same as in the converter.

(defun field-string (field)
  (ns:ns-string-to-lisp (ns:objc field "stringValue" :pointer)))

(defun (setf field-string) (text field)
  (ns:objc field "setStringValue:"
           :pointer (ns:autorelease (ns:make-ns-string text)))
  text)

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

(defun make-label (text x y width height &key (alignment 0))
  (let ((label (make-instance 'ns:text-field
                              :x x :y y :w width :h height
                              :editable nil
                              :text text)))
    (ns:objc label "setBezeled:" :bool nil)
    (ns:objc label "setDrawsBackground:" :bool nil)
    (ns:objc label "setSelectable:" :bool nil)
    (ns:objc label "setAlignment:" :long alignment)
    label))

(defun make-input (x y width height)
  (let ((field (make-instance 'ns:text-field
                              :x x :y y :w width :h height
                              :editable t)))
    (ns:objc field "setUsesSingleLineMode:" :bool t)
    (ns:objc field "setPlaceholderString:"
             :pointer (ns:autorelease (ns:make-ns-string "New to-do")))
    field))

(defun make-button (title x y width height)
  (make-instance 'ns:button
                 :x x :y y :w width :h height
                 :title title))

;;; The table's data source.
;;;
;;; An NSTableView does not hold rows. It asks another object, its data
;;; source, how many rows there are and what goes in each cell. That object
;;; must be an Objective-C object that answers these messages:
;;;
;;;   numberOfRowsInTableView:
;;;   tableView:objectValueForTableColumn:row:
;;;   tableView:setObjectValue:forTableColumn:row:
;;;
;;; cl-nextstep has no class for this, so we make one at runtime: a subclass of
;;; NSObject called TodoDataSource whose methods are Lisp callbacks.

(cffi:defcfun ("objc_allocateClassPair" allocate-class-pair) :pointer
  (superclass :pointer)
  (name :string)
  (extra-bytes :size))

(cffi:defcfun ("objc_registerClassPair" register-class-pair) :void
  (class :pointer))

(cffi:defcfun ("class_replaceMethod" replace-method) :pointer
  (class :pointer)
  (selector :pointer)
  (implementation :pointer)
  (types :string))

;;; An error must not unwind through AppKit's drawing code, so each callback
;;; reports the error and returns a harmless value instead.
(defmacro with-errors-reported ((default) &body body)
  `(handler-case (progn ,@body)
     (error (condition)
       (format *error-output* "~&Table data source error: ~A~%" condition)
       (finish-output *error-output*)
       ,default)))

;;; The callbacks only forward to ordinary functions. Redefine ROW-COUNT,
;;; CELL-VALUE or SET-CELL-VALUE in Sly and the next redraw uses the new
;;; definition.

(cffi:defcallback number-of-rows :long
    ((self :pointer) (cmd :pointer) (table-view :pointer))
  (declare (ignore self cmd table-view))
  (with-errors-reported (0)
    (row-count)))

(cffi:defcallback object-value :pointer
    ((self :pointer) (cmd :pointer) (table-view :pointer)
     (column :pointer) (row :long))
  (declare (ignore self cmd table-view))
  (with-errors-reported ((cffi:null-pointer))
    (cell-value (column-identifier column) row)))

(cffi:defcallback set-object-value :void
    ((self :pointer) (cmd :pointer) (table-view :pointer)
     (value :pointer) (column :pointer) (row :long))
  (declare (ignore self cmd table-view))
  (with-errors-reported (nil)
    (set-cell-value (column-identifier column) row value)))

(defun ensure-data-source-class ()
  "Define the TodoDataSource class, or refresh its methods if it exists."
  (let* ((existing (ns:cls "TodoDataSource"))
         (new-p (cffi:null-pointer-p existing))
         (class (if new-p
                    (allocate-class-pair (ns:cls "NSObject") "TodoDataSource" 0)
                    existing)))
    ;; The type strings describe return and argument types:
    ;; q = NSInteger, @ = object, : = selector, v = void.
    (replace-method class (ns:sel "numberOfRowsInTableView:")
                    (cffi:callback number-of-rows) "q@:@")
    (replace-method class (ns:sel "tableView:objectValueForTableColumn:row:")
                    (cffi:callback object-value) "@@:@@q")
    (replace-method class (ns:sel "tableView:setObjectValue:forTableColumn:row:")
                    (cffi:callback set-object-value) "v@:@@@q")
    (when new-p
      (register-class-pair class))
    class))

(defun ensure-data-source ()
  "Return the one TodoDataSource instance. A table does not retain its data
source, so this variable keeps it alive."
  (ensure-data-source-class)
  (or *data-source*
      (setf *data-source* (ns:new "TodoDataSource"))))

(defun column-identifier (column)
  (ns:ns-string-to-lisp (ns:objc column "identifier" :pointer)))

(defun row-count ()
  (length *items*))

(defun cell-value (column row)
  "Return the Objective-C object to show for COLUMN in ROW."
  (let ((item (nth row *items*)))
    (cond ((null item)
           (cffi:null-pointer))
          ((string= column "done")
           (ns:objc "NSNumber" "numberWithBool:" :bool (item-done item) :pointer))
          (t
           (ns:autorelease (ns:make-ns-string (item-title item)))))))

(defun set-cell-value (column row value)
  "Store VALUE after the user clicks a checkbox or edits a title."
  (let ((item (nth row *items*)))
    (when item
      (if (string= column "done")
          (setf (item-done item) (ns:objc value "boolValue" :bool))
          (let ((title (clean-title (ns:ns-string-to-lisp value))))
            (if title
                (setf (item-title item) title)
                (beep))))
      (update-status))))

;;; The table.

(defun make-column (identifier title width)
  (let ((column (ns:objc (ns:alloc "NSTableColumn") "initWithIdentifier:"
                         :pointer (ns:autorelease (ns:make-ns-string identifier))
                         :pointer)))
    (ns:objc column "setTitle:" :pointer (ns:autorelease (ns:make-ns-string title)))
    (ns:objc column "setWidth:" :double (float width 1d0))
    column))

(defun make-checkbox-cell ()
  (let ((cell (ns:new "NSButtonCell")))
    (ns:objc cell "setButtonType:" :unsigned-long +button-type-switch+)
    (ns:objc cell "setTitle:" :pointer (ns:autorelease (ns:make-ns-string "")))
    cell))

(defun make-table (x y width height)
  "Return a scroll view holding a two-column table, and the table itself."
  (let ((scroll (ns:objc (ns:alloc "NSScrollView") "initWithFrame:"
                         (:struct ns:rect) (ns:rect x y width height)
                         :pointer))
        (table (ns:objc (ns:alloc "NSTableView") "initWithFrame:"
                        (:struct ns:rect) (ns:rect 0 0 width height)
                        :pointer))
        (done (make-column "done" "Done" *done-column-width*))
        (title (make-column "title" "To-do"
                            (- width *done-column-width* *gap* 20))))
    (ns:objc done "setDataCell:" :pointer (ns:autorelease (make-checkbox-cell)))
    (ns:objc table "addTableColumn:" :pointer (ns:autorelease done))
    (ns:objc table "addTableColumn:" :pointer (ns:autorelease title))
    (ns:objc table "setUsesAlternatingRowBackgroundColors:" :bool t)
    (ns:objc table "setDataSource:" :pointer (ensure-data-source))
    (ns:objc scroll "setDocumentView:" :pointer (ns:autorelease table))
    (ns:objc scroll "setHasVerticalScroller:" :bool t)
    (ns:objc scroll "setBorderType:" :unsigned-long +bezel-border+)
    (values scroll table)))

;;; Updating the window.

(defun status-text (items)
  (format nil "~D of ~D done" (done-count items) (length items)))

(defun update-status ()
  (when *status-label*
    (setf (field-string *status-label*) (status-text *items*))))

(defun refresh ()
  "Make the window show *ITEMS* again. Call on the main thread."
  (when *table-view*
    (ns:objc *table-view* "reloadData"))
  (update-status))

(defun add-todo (title)
  "Add TITLE to the list and update the live window. Safe to call from Sly."
  (let ((clean (or (clean-title title)
                   (error "~S is not a to-do title." title))))
    (flet ((add-it ()
             (setf *items* (add-item *items* clean))
             (refresh)))
      (if *event-loop-started*
          (ns:with-event-loop ()
            (add-it))
          (add-it)))
    clean))

#+nil
(add-todo "Buy milk")

;;; Actions.

(defun add-from-field (sender)
  (declare (ignore sender))
  (let ((title (clean-title (field-string *new-item-field*))))
    (cond (title
           (setf *items* (add-item *items* title))
           (setf (field-string *new-item-field*) "")
           (refresh))
          (t
           (beep)))))

(defun remove-selected (sender)
  (declare (ignore sender))
  (let ((row (ns:objc *table-view* "selectedRow" :long)))
    (cond ((minusp row)
           (beep))
          (t
           (setf *items* (remove-item-at *items* row))
           (refresh)))))

(defun clear-completed (sender)
  (declare (ignore sender))
  (cond ((zerop (done-count *items*))
         (beep))
        (t
         (setf *items* (remove-done-items *items*))
         (refresh))))

;;; Window.

(defun development-image-p ()
  "True when a SLIME/Sly REPL is attached to this image."
  (or (member :slynk *features*)
      (member :swank *features*)))

(defun forget-widgets ()
  "Drop Lisp references to AppKit widgets after the window closes."
  (setf *new-item-field* nil
        *table-view* nil
        *status-label* nil))

(defun window-closed (&key quit-on-close)
  (forget-widgets)
  (when quit-on-close
    (ns:quit)))

(defun show-window (&key quit-on-close)
  "Create the to-do window and show it."
  (let* ((win (make-instance 'ns:window
                             :title "To-do"
                             :w *window-width*
                             :h *window-height*
                             :resizable nil
                             :close-fn (lambda ()
                                         (window-closed
                                          :quit-on-close quit-on-close))))
         (inner-width (- *window-width* (* 2 *margin*)))
         ;; Top row: text field and Add button.
         (top-button-y (- *window-height* *margin* *button-height*))
         (field-y (+ top-button-y (floor (- *button-height* *row-height*) 2)))
         (field-width (- inner-width *button-width* *gap*))
         (field (make-input *margin* field-y field-width *row-height*))
         (add (make-button "Add"
                           (+ *margin* field-width *gap*) top-button-y
                           *button-width* *button-height*))
         ;; Bottom row: Remove, Clear Done, and the status label.
         (clear-width 110)
         (remove (make-button "Remove" *margin* *margin*
                              *button-width* *button-height*))
         (clear (make-button "Clear Done"
                             (+ *margin* *button-width* *gap*) *margin*
                             clear-width *button-height*))
         (status-x (+ *margin* *button-width* *gap* clear-width *gap*))
         (status (make-label "" status-x
                             (+ *margin* (floor (- *button-height* *row-height*) 2))
                             (- *window-width* status-x *margin*) *row-height*
                             :alignment +align-right+))
         ;; Middle: the table fills the space between the rows.
         (table-y (+ *margin* *button-height* *gap*))
         (table-height (- top-button-y *gap* table-y)))
    (multiple-value-bind (scroll table)
        (make-table *margin* table-y inner-width table-height)
      (setf *new-item-field* field
            *table-view* table
            *status-label* status)
      (set-widget-action field 'add-from-field)
      (set-widget-action add 'add-from-field)
      (set-widget-action remove 'remove-selected)
      (set-widget-action clear 'clear-completed)
      (ns:add-subviews (ns:content-view win)
                       field add scroll remove clear status)
      (refresh)
      (ns:objc win "center")
      (ns:window-show win)
      (ns:objc win "makeFirstResponder:" :pointer (ns::cocoa-ref field))
      win)))

(defun main (&key (quit-on-close (not (development-image-p))))
  "Open the to-do window and run the AppKit event loop.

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
