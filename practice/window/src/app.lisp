;;;; app.lisp --- Open a native macOS window via cl-nextstep.

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-posix))

(uiop:define-package #:window
  (:use #:cl)
  (:local-nicknames (#:ns #:cl-nextstep))
  (:export #:main #:toplevel))

(in-package #:window)

(defvar *event-loop-started* nil)

(defun show-window (&key (title "Window") (width 640) (height 480)
                      (quit-on-close t))
  "Create and show a titled, resizable AppKit window."
  (let ((win (make-instance 'ns:window
                            :title title
                            :w width
                            :h height
                            :close-fn (when quit-on-close #'ns:quit))))
    (ns:objc win "center")
    (ns:window-show win)
    win))

(defun main (&key (title "Window") (width 640) (height 480))
  "Open a native macOS window and run the AppKit event loop.

From the shell this blocks until the window is closed (or Cmd-Q).
From a SLIME/Sly REPL it hijacks the process main thread, then
returns; later calls just open another window."
  (flet ((open-it ()
           (show-window :title title :width width :height height)))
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
  (main)
  (uiop:quit 0))
