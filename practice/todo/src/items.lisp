;;;; items.lisp --- To-do items, with no AppKit code.
;;;;
;;;; The app keeps a list of ITEMs and asks these functions to change it.
;;;; Nothing here touches the window, so you can test it at the REPL
;;;; without starting the event loop.

(defpackage #:todo/items
  (:use #:cl)
  (:export #:item
           #:make-item
           #:item-title
           #:item-done
           #:clean-title
           #:add-item
           #:remove-item-at
           #:remove-done-items
           #:done-count))

(in-package #:todo/items)

(defstruct item
  (title "" :type string)
  (done nil :type boolean))

(defun clean-title (string)
  "Return STRING without surrounding whitespace, or NIL if nothing is left."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) string)))
    (when (plusp (length trimmed))
      trimmed)))

(defun add-item (items title)
  "Return ITEMS with a new, unfinished item titled TITLE at the end."
  (append items (list (make-item :title title))))

(defun remove-item-at (items index)
  "Return ITEMS without the item at INDEX."
  (loop for item in items
        for i from 0
        unless (= i index)
          collect item))

(defun remove-done-items (items)
  "Return ITEMS without the finished ones."
  (remove-if #'item-done items))

(defun done-count (items)
  "Return how many ITEMS are finished."
  (count-if #'item-done items))
