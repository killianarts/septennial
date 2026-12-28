(defpackage #:almighty-bolt-almighty/t/almighty
  ;; The library's public package, and what shows an app with no window and works it, are used whole.
  (:use #:cl #:lisp-unit2 #:almighty-bolt #:almighty-bolt/test-support/screen)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:checks #:almighty-bolt/test-support/style-checks)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:almighty #:almighty-bolt-almighty)))

(in-package #:almighty-bolt-almighty/t/almighty)

;;; Apps drawn in :almighty, :almighty-lisp and :almighty-dark, with no window: what each widget is drawn
;;; with, in which colors, that its words can be read, and that it works.

(defun screen-hash (screen)
  (core:display-list-hash (screen-list screen)))

(define-test almighty-is-written-down-and-read-again-and-can-be-read ()
  (dolist (theme '(:almighty :almighty-lisp :almighty-dark))
    (checks:check-theme theme :almighty)))

(define-test almighty-has-a-caret-that-blinks ()
  (dolist (theme '(:almighty :almighty-lisp :almighty-dark))
    (checks:check-caret theme)))

(define-test almighty-has-scrollbars-that-are-dragged ()
  (dolist (theme '(:almighty :almighty-lisp :almighty-dark))
    (checks:check-scrollbars theme)))

(define-test almighty-draws-an-icon-in-the-color-of-the-words-beside-it ()
  (checks:check-icons :almighty)
  (checks:check-icons :almighty-lisp :plain :face-text :own :face-text)
  (checks:check-icons :almighty-dark :plain :face-text :own :button-text))

(define-test almighty-gives-windows-a-light-theme-and-a-dark-one-if-nothing-else-has ()
  (assert-eq :almighty (theme-name (window-theme :light)))
  (assert-eq :almighty-dark (theme-name (window-theme :dark))))

(define-test a-button-in-almighty-is-pressed-and-says-so ()
  (let* ((presses 0)
         (screen (show-one (:almighty) (when (button "Go" :id :go) (incf presses))))
         (resting (screen-hash screen)))
    (hold-at screen :go :pressed)
    (assert-false (eql resting (screen-hash screen)))
    (pointer screen :up 25 25 :button 0)
    (assert-eql 1 presses)
    (pointer screen :move 1 1)
    (assert-eql resting (screen-hash screen))))

(define-test almighty-is-square-with-no-blur ()
  ;; Every widget, a dialog and a toast.
  (dolist (theme '(:almighty :almighty-lisp :almighty-dark))
    (let ((commands (commands-of (show-sized (lambda () (make-showcase theme)) 800f0 1400f0))))
      (assert-true (of-kind core:+command-rounded-gradient+ commands) theme)
      (assert-false (of-kind core:+command-shadow+ commands) theme)
      (loop :for (kind nil nil nil nil radius) :in commands
            :when (or (= kind core:+command-rounded-rect+) (= kind core:+command-rounded-gradient+)
                      (= kind core:+command-checkerboard+) (> kind core:+command-rounded-stroke+))
              :do (assert-true (zerop radius) theme kind)))))

(define-test almighty-pressables-are-light-cast-nothing-and-keep-their-size-in-every-state ()
  (let ((ink (theme-setting (find-theme :almighty) :text)))
    ;; How light the top of the face is, at rest, under the pointer and pressed.
    (loop :for (look . levels) :in '((:primary #xD8 #xE4 #xC2) (:secondary #xEA #xF3 #xD2)
                                     (:plain nil #xF3 #xD2) (:pressable #xEA #xF3 #xD2)
                                     (:look-button #xD8 #xE4 #xC2) (:colored) (:toggle #xC2 #xC2 #xC2)
                                     (:menu #xEA #xF3 nil) (:dropdown #xEA #xF3 nil)
                                     (:plain-dropdown nil #xF3 nil))
          :do (let* ((screen (show-pressable :almighty look))
                     (box (box-of screen :go))
                     (faces '()))
                (destructuring-bind (x y w h) box
                  (loop :for state :in '(:normal :hover :pressed)
                        :for level := (pop levels)
                        ;; Pressed, a dropdown and a menu button show their menu, which is not theirs.
                        :unless (and (eq state :pressed) (member look '(:menu :dropdown :plain-dropdown)))
                          :do (hold-at screen :go state)
                              (assert-equal box (box-of screen :go) look state)
                              (let ((face (seventh (first (of-kind core:+command-rounded-gradient+
                                                                   (commands-of screen))))))
                                (push (list face (mapcar #'cddr (commands-over screen :go))) faces)
                                (when level
                                  (assert-true (near-gray-p face level) look state face))
                                (when face
                                  (assert-true (> (contrast-ratio face ink) 10) look state)))
                              (loop :for (kind cx cy cw ch nil color) :in (commands-of screen)
                                    :do (when (= kind core:+command-glyph+)
                                          (assert-eql ink color look state))
                                        ;; Nothing is drawn past its edge (a plain dropdown's face is
                                        ;; two points wider on each side); what is as large as the
                                        ;; window is its background.
                                        (unless (or (= kind core:+command-glyph+) (>= cw 300))
                                          (let ((past (if (eq look :plain-dropdown) 2 0)))
                                            (assert-true (and (<= (- x past) cx) (<= y cy)
                                                              (<= (+ cx cw) (+ x w past 0.01))
                                                              (<= (+ cy ch) (+ y h 0.01)))
                                                         look state cx cy cw ch))))))
                (unless (eq look :toggle)
                  (assert-eql (length faces) (length (remove-duplicates faces :test #'equal)) look))))))

;;; Almighty with every word where it would be if the style moved none.
(define-style still-style (almighty:almighty-style))

(defmethod style-text-shift ((style still-style) widget &key &allow-other-keys)
  (declare (ignore widget))
  (values 0f0 0f0))

(define-test almighty-words-are-balanced-in-a-face-and-go-down-with-it ()
  ;; The same theme in a style that moves no words has them where they would be.
  (let ((unmoved (make-theme :name :test-unmoved :base :almighty :style :still)))
    (labels ((words-at (screen)
               ;; Where the first letter of the words is, and the icon if there is one.
               (let* ((commands (commands-of screen))
                      (letter (find-if (lambda (command)
                                         (and (= (first command) core:+command-glyph+)
                                              (= (sixth command) (char-code #\G))))
                                       commands))
                      (icon (find core:+command-image-tinted+ commands :key #'first)))
                 (append (subseq letter 1 3) (and icon (subseq icon 1 3)))))
             (shift (look state &optional open)
               (flet ((place (theme state)
                        (let ((screen (show-pressable theme look)))
                          (if open (click screen :go) (hold-at screen :go state))
                          (list (words-at screen) (box-of screen :go)
                                (let ((words (node-of screen :words))) (and words (s:node-bounds words)))))))
                 (destructuring-bind (words box . bounds) (place :almighty state)
                   (destructuring-bind (rest its-box . its-bounds)
                       (place unmoved :normal)
                     ;; What a press finds and what a screen reader reads are where they were.
                     (assert-equal its-box box look state)
                     (assert-equal its-bounds bounds look state)
                     (mapcar #'- words rest))))))
      ;; Right and down; of the button with an icon, its words and then the icon, which goes up to the
      ;; middle of the face.
      (loop :for (look normal hover pressed)
              :in '((:primary (0f0 0.125f0) (0f0 0.125f0) (1f0 1.125f0))
                    (:plain (0f0 0.125f0) (0f0 0.125f0) (1f0 1.125f0))
                    (:icon (0f0 0.125f0 0f0 -1f0) (0f0 0.125f0 0f0 -1f0) (1f0 1.125f0 1f0 0f0))
                    (:off (0f0 0.125f0) (0f0 0.125f0) (0f0 0.125f0))
                    (:pressable (0f0 0f0) (0f0 0f0) (1f0 1f0))
                    (:colored (0f0 0f0) (0f0 0f0) (1f0 1f0))
                    (:toggle (0f0 1f0) (0f0 1f0) (1f0 1f0))
                    (:menu (0f0 0f0) (0f0 0f0) (0f0 1f0))
                    (:dropdown (0f0 0f0) (0f0 0f0) (0f0 1f0))
                    (:field (0f0 0f0) (0f0 0f0) (0f0 0f0))
                    (:plain-dropdown (0f0 1f0) (0f0 1f0) (0f0 2f0))
                    (:tabs (0f0 1f0) (0f0 1f0) (0f0 1f0))
                    (:checkbox (0f0 1.5f0) (0f0 1.5f0) (0f0 1.5f0))
                    (:switch (0f0 1.5f0) (0f0 1.5f0) (0f0 1.5f0))
                    (:radio (0f0 1.5f0) (0f0 1.5f0) (0f0 1.5f0)))
            :do (assert-equal normal (shift look :normal) look)
                (assert-equal hover (shift look :hover) look)
                (assert-equal pressed (shift look :pressed) look))
      (assert-equal '(0f0 1f0) (shift :dropdown nil t))
      (assert-equal '(0f0 2f0) (shift :plain-dropdown nil t)))
    ;; Of two segments with the same word, the chosen one's is a point lower.
    (let* ((screen (show-one (:almighty) (choice '("Go" "Go") 1 :id :go :style :segmented)))
           (tops (loop :for (kind nil y nil nil code) :in (commands-of screen)
                       :when (and (= kind core:+command-glyph+) (= code (char-code #\G))) :collect y)))
      (assert-eql 1f0 (- (second tops) (first tops))))))

(define-test almighty-tabs-and-plain-dropdowns-do-not-grow-with-the-buttons ()
  (flet ((height (look)
           (fourth (box-of (show-one (:almighty)
                             (ecase look
                               (:button (button "Go" :id :go))
                               (:segmented (choice '("Go" "Come") 0 :id :go :style :segmented))
                               (:tabs (tabs '("Go" "Come") 0 :id :go))
                               (:field (text-field "Go" :id :go))
                               (:field-dropdown (dropdown '("Go") 0 :id :go :style :field))
                               (:plain (dropdown '("Go") 0 :id :go :style :plain))))
                           :go))))
    ;; Of words 14 points tall.
    (assert-equal '(26f0 26f0 24f0 20f0)
                  (mapcar #'height '(:button :segmented :tabs :plain)))
    (assert-eql (height :field) (height :field-dropdown))))

(define-test almighty-fields-are-flat-with-a-shade-inside-and-a-list-box-has-none ()
  (flet ((chrome (look)
           (let ((screen (show-one (:almighty)
                           (ecase look
                             (:field (text-field "Go" :id :go))
                             (:off (text-field "Go" :id :go :enabled nil))
                             (:invalid (text-field "Go" :id :go :invalid t))
                             (:area (text-area "Go" :id :go :width 200 :rows 3))
                             (:combo (combo-box "Go" '() :id :go))
                             (:dropdown (dropdown '("Go") 0 :id :go :style :field))
                             (:list (list-box '("Go" "Come") 1 :id :go :rows 3))))))
             (values (commands-over screen :go) (box-of screen :go) screen)))
         (hairline-p (command) (= (first command) (+ core:+command-rounded-stroke+ 4))))
    (dolist (look '(:field :area :combo :dropdown))
      (multiple-value-bind (commands box) (chrome look)
        (destructuring-bind (x y w h) box
          ;; One color as large as the field, and nothing lighter over a part of it, however tall it is.
          ;; What is drawn over it in its left half is its shade: along the top, and down the left.
          (assert-equal (append (list core:+command-rect+) box
                                (list 0f0 (theme-setting (find-theme :almighty) :field-fill)))
                        (first commands) look)
          (let ((shades (loop :for command :in (rest (of-kind core:+command-rect+ commands))
                              :when (< (second command) (+ x 4)) :collect command)))
            (assert-equal (list (list (1+ x) (+ y 3) 1f0 (- h 4)) (list (1+ x) (1+ y) (- w 2) 2f0))
                          (loop :for shade :in shades :collect (subseq shade 1 5)) look)
            (dolist (shade shades)
              (assert-eql #x00000033 (seventh shade) look)))
          (assert-true (hairline-p (first (edge-strokes commands))) look))))
    ;; Not enabled, its edge is solid and pale.
    (let ((edge (first (edge-strokes (chrome :off)))) (list (screen-list (nth-value 2 (chrome :off)))))
      (assert-eql (theme-setting (find-theme :almighty) :button-disabled) (seventh edge))
      (assert-false (loop :for i :below (core:display-list-count list)
                          :thereis (and (> (core:display-list-kind list i) core:+command-rounded-stroke+)
                                        (plusp (core:display-list-extra list i))))))
    (assert-true (of-kind core:+command-checkerboard+ (chrome :invalid)))
    (multiple-value-bind (commands box) (chrome :list)
      (assert-false (of-kind core:+command-rounded-gradient+ commands))
      (let ((ground (first (of-kind core:+command-rect+ commands))))
        (assert-equal box (subseq ground 1 5))
        (assert-eql (theme-setting (find-theme :almighty) :field-fill) (seventh ground)))
      (assert-false (find #x00000033 (of-kind core:+command-rect+ commands) :key #'seventh)))))

(define-test almighty-shows-the-keyboard-with-one-thin-line-and-the-caret-with-a-plain-bar ()
  (dolist (look '(:button :field :area :list :checkbox))
    (let* ((screen (show-one (:almighty)
                     (ecase look
                       (:button (button "Go" :id :go))
                       (:field (text-field "Go" :id :go))
                       (:area (text-area "Go" :id :go :width 200 :rows 3))
                       (:list (list-box '("Go" "Come") 1 :id :go :rows 3))
                       (:checkbox (checkbox "Go" nil :id :go)))))
           (before (commands-of screen)))
      (key screen #\Tab)
      ;; All that the keyboard adds to what was drawn: a line a point away from the outline, seen
      ;; through, and in what is typed in a bar. The outline is as it was.
      (let ((added (set-difference (commands-of screen) before :test #'equal))
            (typed-in (member look '(:field :area))))
        (assert-false (set-difference before (commands-of screen) :test #'equal) look)
        (assert-eql (if typed-in 2 1) (length added) look)
        (let ((ring (first (edge-strokes added))))
          (assert-eql (+ core:+command-rounded-stroke+ 4) (first ring) look)
          (destructuring-bind (x y w h) (box-of screen :go)
            (assert-equal (if (eq look :checkbox)
                              (list (- x 2) (+ y 1) 20f0 20f0)
                              (list (- x 2) (- y 2) (+ w 4) (+ h 4)))
                          (subseq ring 1 5) look))
          (assert-true (< 100 (logand (seventh ring) #xFF) 200) look))
        (when typed-in
          (let ((caret (first (of-kind core:+command-rect+ added))))
            (assert-eql 1.5f0 (fourth caret) look)
            (assert-true (> (fifth caret) 10) look)))))))

(define-test almighty-has-no-shade-where-there-is-more-to-scroll-to ()
  (let ((screen (show-sized (lambda () (make-barred :almighty)) 400f0 640f0)))
    (flet ((shades ()
             ;; Gradients as wide as what scrolls; a bar's thumb is as wide as the bar.
             (remove-if (lambda (command) (< (fourth command) 180))
                        (of-kind core:+command-rounded-gradient+ (commands-of screen)))))
      (dolist (id '(:scroll :lazy :list))
        (assert-false (shades) id)
        ;; In the middle there is more both ways.
        (let ((y (drag-in screen id 216 10 50)))
          (assert-false (shades) id)
          (pointer screen :up 216 y :button 0))))))

(define-test almighty-chosen-menu-row-is-dark-with-light-words-and-a-dialog-has-one-frame ()
  (let ((screen (show-pressable :almighty :dropdown))
        (theme (find-theme :almighty)))
    (click screen :go)
    ;; The faces drawn after the dropdown's own: the menu's, light and with no frame inside it, and the
    ;; chosen row's.
    (destructuring-bind (own menu row) (of-kind core:+command-rounded-gradient+ (commands-of screen))
      (declare (ignore own))
      (assert-true (near-gray-p (seventh menu) #xF6))
      (assert-true (near-gray-p (seventh row) #x40))
      (flet ((inside-p (command box)
               (destructuring-bind (x y w h) (subseq box 1 5)
                 (and (<= x (second command) (+ x w)) (<= y (third command) (+ y h))))))
        (assert-equal (list (subseq menu 1 5) (subseq row 1 5))
                      (loop :for stroke :in (edge-strokes (commands-of screen))
                            :when (inside-p stroke menu) :collect (subseq stroke 1 5)))
        (let ((words (of-kind core:+command-glyph+ (commands-of screen))))
          ;; Its tick and its words.
          (assert-equal (make-list 3 :initial-element (theme-setting theme :button-text))
                        (loop :for word :in words :when (inside-p word row) :collect (seventh word)))
          (assert-equal (make-list 4 :initial-element (theme-setting theme :text))
                        (loop :for word :in words
                              :when (and (inside-p word menu) (not (inside-p word row)))
                                :collect (seventh word)))))))
  (let ((screen (show-one (:almighty :width 400f0)
                  (stack (:id :all :width 360 :height 160)
                    (dialog (:id :ask :open t :title "Sure?") (label "Go" :id :words))))))
    (assert-eql 1 (length (edge-strokes (commands-over screen :ask))))))

(define-test almighty-draws-the-button-color-of-a-theme-as-it-is-if-it-is-not-a-gray ()
  (flet ((words (screen)
           (remove-duplicates (mapcar #'seventh (of-kind core:+command-glyph+ (commands-over screen :go)))))
         (face (screen)
           (seventh (first (of-kind core:+command-rounded-gradient+ (commands-over screen :go)))))
         (has-p (color screen)
           (find color (commands-over screen :go) :key #'seventh)))
    ;; The accent is the button color; on blue, the words are the theme's white. A yellow given alone
    ;; keeps the theme's white too, which cannot be read on it, so the words are its ink.
    (loop :for (theme color words)
            :in (list (list (make-theme :name :test-blue :base :almighty :accent "#1f6fd0") #x1F6FD0FF #xFFFFFFFF)
                      (list (make-theme :name :test-yellow :base :almighty :button "#f0b400")
                            #xF0B400FF #x000000FF))
          :do (dolist (look '(:primary :icon :look-button :toggle))
                (let ((screen (show-pressable theme look)) (faces '()))
                  (dolist (state '(:normal :hover :pressed))
                    (hold-at screen :go state)
                    (push (face screen) faces)
                    (assert-equal (list words) (words screen) look state)
                    (assert-true (> (contrast-ratio (face screen) words) 3.5) look state))
                  (cond ((eq look :toggle)
                         (assert-true (< (contrast-ratio (first faces) color) 1.4)))
                        (t (assert-eql color (third faces) look)
                           (assert-eql 3 (length (remove-duplicates faces)) look)))
                  (when (eq look :icon)
                    (assert-eql words (seventh (first (of-kind core:+command-image-tinted+
                                                               (commands-over screen :go))))))))
              ;; What is not a primary button is as light as it was.
              (loop :for (look level) :in '((:secondary #xEA) (:pressable #xEA) (:dropdown #xEA) (:off #xF0))
                    :do (assert-true (near-gray-p (face (show-pressable theme look)) level) look))
              (assert-equal '(#x000000FF) (words (show-pressable theme :secondary)))
              ;; What says that something is on is in the color, unless it is not enabled.
              (dolist (look '(:box :tick :switch :radio :slider))
                (dolist (enabled '(t nil))
                  (let ((screen (show-one (theme)
                                  (ecase look
                                    (:box (checkbox "Go" t :id :go :enabled enabled))
                                    (:tick (checkbox "Go" t :id :go :enabled enabled :style :tick))
                                    (:switch (switch "Go" t :id :go :enabled enabled))
                                    (:radio (choice '("Go" "Come") 0 :id :go :enabled enabled))
                                    (:slider (slider 40 0 100 :id :go :style :line :width 200 :enabled enabled))))))
                    (if enabled
                        (assert-true (has-p color screen) look)
                        (assert-false (has-p color screen) look)))))
              (let ((screen (show-pressable theme :dropdown)))
                (click screen :go)
                (destructuring-bind (own menu row) (of-kind core:+command-rounded-gradient+ (commands-of screen))
                  (declare (ignore own))
                  (assert-true (near-gray-p (seventh menu) #xF6))
                  (assert-eql color (seventh row))
                  (assert-equal (make-list 3 :initial-element words)
                                (loop :for (kind nil y nil nil nil ink) :in (commands-of screen)
                                      :when (and (= kind core:+command-glyph+)
                                                 (< (third row) y (+ (third row) (fifth row))))
                                        :collect ink))))
              ;; On and not enabled, a toggle can still be read.
              (let ((screen (show-one (theme)
                              (pressable (:id :go :all 6 :selected t :enabled nil) (label "Go" :id :words)))))
                (assert-true (> (contrast-ratio (face screen) (first (words screen))) 3.5))))
    ;; A gray leaves the face light and its words ink.
    (let ((screen (show-pressable (make-theme :name :test-gray :base :almighty :button "#707478") :primary)))
      (assert-true (> (contrast-ratio (face screen) #x000000FF) 10))
      (assert-equal '(#x000000FF) (words screen)))))

;;; --- the Almighty style in the colors of almighty-lisp ---

;;; --- the colors of almighty-lisp ---

(defun far-color (command)
  "The other color of COMMAND, a gradient or a checkerboard, as COMMANDS-OF has it with the extra field at
the end: six bits of each channel are kept."
  (let ((packed (round (eighth command))))
    (flet ((channel (at) (round (* (ldb (byte 6 at) packed) 255) 63)))
      (core:pack-color (channel 18) (channel 12) (channel 6) (channel 0)))))

(defun lit (color layers x y)
  "COLOR under those of LAYERS, commands that let it show through, the last drawn first, that are over X, Y."
  (dolist (layer (reverse layers) color)
    (destructuring-bind (left top w h) (subseq layer 1 5)
      (when (and (<= left x (+ left w)) (<= top y (+ top h)))
        (setf color (mix-colors color (with-alpha (seventh layer) 255)
                                (/ (ldb (byte 8 0) (seventh layer)) 255)))))))

(defun words-on-grounds (screen &key lit)
  "Each letter and each icon that SCREEN draws, as its color and a list of the colors under the middle of
it: those of the last thing drawn there that is opaque, both if it goes from one to another. Light and shade
that let it show through are counted if LIT: for a face, four points in from its top and from its foot, past
its lip."
  (let* ((list (screen-list screen))
         (commands (loop :for command :in (commands-of screen) :for i :from 0
                         :collect (append command (list (core:display-list-extra list i)))))
         (drawn '()) (found '()))
    (dolist (command commands (nreverse found))
      (destructuring-bind (kind x y w h radius color extra) command
        (declare (ignore radius extra))
        (cond ((or (= kind core:+command-glyph+) (= kind core:+command-image-tinted+))
               (let* ((cx (+ x (/ w 2))) (cy (+ y (/ h 2)))
                      (at (position-if (lambda (under)
                                         (destructuring-bind (ux uy uw uh) (subseq under 1 5)
                                           (and (= (ldb (byte 8 0) (seventh under)) 255)
                                                (<= ux cx (+ ux uw)) (<= uy cy (+ uy uh)))))
                                       drawn)))
                 (when at
                   (let* ((ground (nth at drawn))
                          (face (= (first ground) core:+command-rounded-gradient+))
                          ;; Not what is on another part of the ground, as the chosen row is of a menu.
                          (layers (and lit
                                       (remove-if-not
                                        (lambda (layer)
                                          (destructuring-bind (lx ly lw lh) (subseq layer 1 5)
                                            (and (< (ldb (byte 8 0) (seventh layer)) 255)
                                                 (or (and (<= lx cx (+ lx lw)) (<= ly cy (+ ly lh)))
                                                     (and face (= lx (1+ (second ground)))
                                                          (= lw (- (fourth ground) 2)))))))
                                        (subseq drawn 0 at)))))
                     (flet ((under (color y) (lit color layers cx y)))
                       (push (list color
                                   (if (member (first ground)
                                               (list core:+command-rect+ core:+command-rounded-rect+))
                                       (list (under (seventh ground) cy))
                                       (list (under (seventh ground) (if face (+ (third ground) 4) cy))
                                             (under (far-color ground)
                                                    (if face (+ (third ground) (fifth ground) -4) cy)))))
                             found))))))
              ((and (plusp (ldb (byte 8 0) color))
                    (or (= kind core:+command-rect+)
                        (and (= (ldb (byte 8 0) color) 255)
                             (member kind (list core:+command-rounded-rect+ core:+command-rounded-gradient+
                                                core:+command-checkerboard+)))))
               (push command drawn)))))))

(defun least-contrast (word)
  "The contrast of WORD, one of WORDS-ON-GROUNDS, with what is under it, where it is least."
  (loop :for ground :in (second word) :minimize (contrast-ratio (first word) ground)))

(defun hue-of (color)
  "Whether COLOR is :yellow or :cyan, or NIL if it is neither."
  (multiple-value-bind (r g b) (unpack-color color)
    (cond ((and (> r 200) (> g 170) (> (- r b) 60)) :yellow)
          ((and (> g 200) (> b 225) (> (- b r) 40)) :cyan))))

(defun face-hue (screen id)
  "The hue of the first face drawn in the box of ID, at its top."
  (let ((face (first (of-kind core:+command-rounded-gradient+ (commands-over screen id)))))
    (and face (hue-of (seventh face)))))

(define-test almighty-lisp-has-colors-of-its-own-and-almighty-needs-none ()
  (let ((again (find-theme (eval (theme-form (find-theme :almighty-lisp))))))
    ;; Written out and read again, it has those that let what is under them show too.
    (assert-equal (theme-extra (find-theme :almighty-lisp)) (theme-extra again))
    (assert-eql #xFFFFFF1A (theme-color :light-disabled again)))
  ;; It draws all of its own from ink and paper.
  (assert-false (theme-extra (find-theme :almighty))))

(defun call-with-worded-screens (theme function)
  "Call FUNCTION with a screen in THEME for each look and state of what has words on it, the least number of
letters it shows, and what it is."
  (dolist (look '(:primary :secondary :plain :icon :pressable :look-button :colored :dark :dark-toggle :glass
                  :toggle :toggle-off :menu :dropdown :field :plain-dropdown :tabs :bare-tabs :segments
                  :checkbox :switch :radio))
    (let ((screen (show-pressable theme look)))
      ;; Pressed, what has a menu shows it.
      (dolist (state '(:normal :hover :pressed))
        (hold-at screen :go state)
        (funcall function screen 2 look state))))
  (funcall function
           (show-one (theme :height 460f0)
             (column (:gap 10)
               (text-field "Typed" :id :a) (text-field "" :id :b :placeholder "Empty")
               (text-field "Wrong" :id :c :invalid t) (combo-box "Typed" '("Typed") :id :d)
               (text-area "Typed" :id :e :rows 2) (code-view "(go)" :id :f :rows 2)
               (checkbox "Tick" t :id :g :style :tick)
               (label "Dim" :id :h :color :dim-text)
               (panel (:id :i :all 4) (label "Dim" :id :j :color :dim-text))))
           35 :fields)
  ;; The chosen row, one with the pointer on it, and one with neither.
  (let ((screen (show-one (theme)
                  (column (:gap 10)
                    (list-box '("One" "Two" "Three") 0 :id :list :rows 3)
                    (tree '("One" "Two") :id :tree :selected "One" :children (constantly nil))))))
    (dolist (id '(:list :tree))
      (destructuring-bind (x y w h) (box-of screen id)
        (declare (ignore w))
        (dolist (down '(0.2 0.7))
          (pointer screen :move (+ x 20) (+ y (* down h)))
          (funcall function screen 17 id down)))))
  (funcall function
           (show-one (theme :width 400f0)
             (stack (:id :all :width 360 :height 160)
               (dialog (:id :ask :open t :title "Sure?") (button "Go" :id :go))))
           7 :dialog)
  ;; A tooltip and a toast are in the window's theme.
  (let ((light (theme-name (window-theme :light))) (dark (theme-name (window-theme :dark))))
    (unwind-protect
         (with-clock (clock)
           (set-window-themes :light theme)
           (let ((screen (show (lambda () (lambda () (button "Go" :id :go :tooltip "Tip") (toast "Done"))))))
             (rest-on screen :go)
             (core:advance-virtual-clock clock 600000000)
             (draw screen)
             (assert-true (tooltip-of screen))
             ;; Its bar is two points wide.
             (assert-true (find-if (lambda (command)
                                     (and (= (fourth command) 2)
                                          (eql (seventh command) (theme-color :secondary (find-theme theme)))))
                                   (of-kind core:+command-rect+ (commands-of screen))))
             (funcall function screen 9 :tooltip)))
      (set-window-themes :light light :dark dark))))

(define-test almighty-lisp-words-can-be-read-on-what-they-are-drawn-on ()
  (let ((navy (theme-color :face-text (find-theme :almighty-lisp)))
        (least 21))
    (call-with-worded-screens
     :almighty-lisp
     (lambda (screen count &rest about)
       ;; At least COUNT letters, or it is not looking at what it is meant to.
       (let ((words (words-on-grounds screen)))
         (assert-true (>= (length words) count) about (length words))
         (dolist (word words)
           (setf least (min least (least-contrast word)))
           (assert-true (>= (least-contrast word) (if (eql (first word) navy) 7.3 4.5))
                        about word (least-contrast word))))))
    ;; It looked at the ones that are the hardest to read.
    (assert-true (< least 5))))

(define-test almighty-lisp-is-yellow-where-chosen-and-cyan-where-live ()
  (loop :for (look . hues) :in '((:primary :yellow :yellow :yellow) (:look-button :yellow :yellow :yellow)
                                 (:toggle :yellow :yellow :yellow) (:checkbox :yellow :yellow :yellow)
                                 (:secondary nil :cyan :cyan) (:pressable nil :cyan :cyan)
                                 (:toggle-off nil :cyan :cyan) (:plain nil :cyan :cyan)
                                 (:dropdown nil :cyan :cyan) (:menu nil :cyan :cyan) (:field nil :cyan :cyan)
                                 (:switch nil :cyan :cyan) (:bare-tabs :cyan :cyan :cyan))
        :do (let ((screen (show-pressable :almighty-lisp look)))
              (loop :for state :in '(:normal :hover :pressed) :for hue :in hues
                    :do (hold-at screen :go state)
                        (assert-eq hue (face-hue screen :go) look state))))
  (flet ((has-p (color screen id)
           (find (theme-color color (find-theme :almighty-lisp)) (commands-over screen id) :key #'seventh)))
    ;; What is chosen.
    (assert-true (has-p :accent (show-pressable :almighty-lisp :switch) :go))
    (assert-true (has-p :diamond-chosen-top (show-pressable :almighty-lisp :radio) :go))
    (let ((segments (of-kind core:+command-rounded-gradient+
                             (commands-of (show-pressable :almighty-lisp :segments)))))
      (assert-equal '(nil :cyan) (mapcar (lambda (face) (hue-of (seventh face))) segments)))
    (let ((screen (show-pressable :almighty-lisp :dropdown)))
      (click screen :go)
      ;; The dropdown's own face, its menu's, and the chosen row's.
      (assert-equal '(:cyan nil :yellow)
                    (mapcar (lambda (face) (hue-of (seventh face)))
                            (of-kind core:+command-rounded-gradient+ (commands-of screen)))))
    ;; What is live: a value, what is held, what has the keyboard, and what is typed at.
    (let ((screen (show-one (:almighty-lisp :height 300f0)
                    (column (:gap 10)
                      (slider 40 0 100 :id :slider :width 200) (slider 40 0 100 :id :line :width 200 :style :line)
                      (progress 0.5 :id :progress :width 200) (spinner :id :spinner)
                      (text-field "Typed" :id :typed)
                      (list-box '("One" "Two" "Three" "Four" "Five") 0 :id :list :rows 3 :width 200)))))
      (dolist (id '(:slider :line :progress :spinner))
        (assert-true (has-p :secondary screen id) id))
      (assert-true (has-p :row-selected screen :list))
      (assert-false (has-p :caret screen :typed))
      (click screen :typed)
      (assert-true (has-p :caret screen :typed))
      (assert-true (find (dpb 153 (byte 8 0) (theme-color :ring (find-theme :almighty-lisp)))
                         (edge-strokes (commands-of screen)) :key #'seventh))
      (destructuring-bind (x y w h) (box-of screen :slider)
        (pointer screen :move (+ x (* 0.4 w)) (+ y (/ h 2)))
        (pointer screen :down (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0 :buttons 1)
        (assert-eq :cyan (face-hue screen :slider))
        (pointer screen :up (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0))
      (destructuring-bind (x y w h) (box-of screen :list)
        (declare (ignore h))
        (assert-eq nil (face-hue screen :list))
        (pointer screen :move (+ x w -8) (+ y 8))
        (pointer screen :down (+ x w -8) (+ y 8) :button 0 :buttons 1)
        (assert-eq :cyan (face-hue screen :list))))))

(define-test almighty-lisp-draws-its-lines-in-the-colors-it-has-for-them ()
  (let ((theme (find-theme :almighty-lisp)))
    (labels ((color (name) (theme-color name theme))
             (colors (screen id kind)
               (remove-duplicates (mapcar #'seventh (of-kind kind (commands-over screen id)))))
             (frame (screen id)
               (remove-duplicates (mapcar #'seventh (edge-strokes (commands-over screen id))))))
      (let ((screen (show-one (:almighty-lisp :width 400f0 :height 500f0)
                      (column (:gap 10 :width 300)
                        (divider :id :plain) (divider :id :dashed :dash 2) (divider :id :thick :thickness 3)
                        (divider :id :own :color :dim-text)
                        (panel (:id :panel :all 6 :width 100) (label "In" :id :in))
                        (split (:id :split :height 40 :width 200) (label "L" :id :l) (label "R" :id :r))
                        (text-area "Typed" :id :area :rows 2) (code-view "(go)" :id :code :rows 2)
                        (text-field "Typed" :id :wrong :invalid t)
                        (tabs '("Go" "Come") 0 :id :tabs)))))
        (dolist (id '(:plain :dashed :thick))
          (assert-equal (list (color :rule)) (colors screen id core:+command-rect+) id))
        (assert-equal (list (color :dim-text)) (colors screen :own core:+command-rect+))
        ;; The head of a panel, and its outline.
        (assert-true (member (color :rule) (colors screen :panel core:+command-rect+)))
        (assert-equal (list (color :line)) (frame screen :panel))
        (assert-true (member (color :rule) (colors screen :split core:+command-rect+)))
        ;; Code has a frame of its own, and so has a field that is refused.
        (assert-equal (list (color :field-border)) (frame screen :area))
        (assert-equal (list (color :secondary)) (frame screen :code))
        (assert-true (member (color :secondary) (colors screen :code core:+command-rect+)))
        (assert-equal (list (color :field-invalid-border)) (frame screen :wrong))
        ;; The rule under tabs, and the top of the chosen one, which stands through it.
        (assert-equal '(2.0 3.0)
                      (sort (loop :for (kind nil nil w h nil line) :in (commands-over screen :tabs)
                                  :when (and (= kind core:+command-rect+) (= line (color :secondary)) (> w 2))
                                    :collect h)
                            #'<))
        ;; A splitter is live while the pointer is on it.
        (let ((line (find (color :rule) (commands-over screen :split) :key #'seventh)))
          (assert-false (member (color :secondary) (colors screen :split core:+command-rect+)))
          (pointer screen :move (second line) (+ (third line) 4))
          (assert-true (member (color :secondary) (colors screen :split core:+command-rect+)))))
      (assert-equal (list (color :line)) (frame (show-pressable :almighty-lisp :primary) :go))
      ;; Not enabled, words are dim and can still be made out, on a color of the app's own too.
      (dolist (own '(nil "#ddeeff" "#203050"))
        (let ((screen (show-one (:almighty-lisp)
                        (pressable (:id :go :all 6 :enabled nil :color own) (label "Go" :id :words)))))
          (dolist (word (words-on-grounds screen))
            (assert-eql (color :dim-text) (first word) own)
            (assert-true (>= (least-contrast word) 2.8) own (least-contrast word)))))
      (let ((screen (show-one (:almighty-lisp)
                      (pressable (:id :go :all 6 :enabled nil :selected t) (label "Go" :id :words)))))
        (dolist (word (words-on-grounds screen))
          (assert-true (>= (least-contrast word) 7) word)))
      ;; The frame of a dialog, and the scrim under it: of this theme, of one that names no
      ;; color for it, and of one that is given its own.
      (loop :for (name scrim) :in (list (list :almighty-lisp #x090F2299) (list :almighty #x00000070)
                                        (list (make-theme :name :test-scrim :base :almighty :scrim "#11223344")
                                              #x11223344))
            :do (let* ((screen (show-one (name :width 400f0)
                                 (stack (:id :all :width 360 :height 160)
                                   (dialog (:id :ask :open t :title "Sure?") (label "Go" :id :words))))))
                  (assert-true (member scrim (mapcar #'seventh (of-kind core:+command-checkerboard+
                                                                        (commands-of screen)))))
                  (when (eq name :almighty-lisp)
                    (assert-equal (list (color :rule)) (frame screen :ask))))))))

(defun assert-draws-every-color-of (name parts)
  "The theme called NAME draws each color of its :EXTRA somewhere. Of the light and of the shade there is a
part, which is more or less by the face: PARTS has the alphas there are of such a color."
  (let ((theme (find-theme name)) (drawn '()))
    (labels ((take (screen)
               (loop :with list := (screen-list screen)
                     :for command :in (commands-of screen) :for i :from 0
                     :do (pushnew (seventh command) drawn)
                         (when (or (= (first command) core:+command-rounded-gradient+)
                                   (= (first command) core:+command-checkerboard+))
                           (pushnew (far-color (append command (list (core:display-list-extra list i)))) drawn))))
             (near-p (a b)
               ;; The far color of a gradient has six bits of each channel.
               (every (lambda (x y) (<= (abs (- x y)) 2))
                      (multiple-value-list (unpack-color a)) (multiple-value-list (unpack-color b)))))
      (dolist (look '(:primary :secondary :plain :off :toggle :checkbox :switch :radio :dropdown :segments))
        (let ((screen (show-pressable name look)))
          (dolist (state '(:normal :hover :pressed))
            (hold-at screen :go state)
            (take screen))))
      (let ((screen (show-one (name :height 640f0)
                      (column (:gap 10)
                        (button "Go" :id :off :enabled nil :style :secondary)
                        (checkbox "Go" t :id :tick :style :tick)
                        (checkbox "Go" t :id :tick-off :style :tick :enabled nil)
                        (choice '("Go" "Come") 0 :id :radio :enabled nil)
                        (switch "Go" nil :id :switch) (slider 40 0 100 :id :slider :width 200)
                        (slider 40 0 100 :id :line :width 200 :style :line)
                        (progress 0.5 :id :progress :width 200) (divider :id :rule)
                        (text-field "Go" :id :field) (text-field "Go" :id :wrong :invalid t)
                        (text-field "Go" :id :field-off :enabled nil)))))
        (take screen)
        (hold-at screen :line :hover)
        (take screen)
        (destructuring-bind (x y w h) (box-of screen :slider)
          (pointer screen :move (+ x (* 0.4 w)) (+ y (/ h 2)))
          (pointer screen :down (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0 :buttons 1)
          (take screen)
          (pointer screen :up (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0))
        (destructuring-bind (x y w h) (box-of screen :tick)
          (declare (ignore w))
          (pointer screen :move (+ x 5) (+ y (/ h 2)))
          (pointer screen :down (+ x 5) (+ y (/ h 2)) :button 0 :buttons 1)
          (take screen)))
      (loop :for (key color) :on (theme-extra theme) :by #'cddr
            :do (dolist (alpha (getf parts key (list (ldb (byte 8 0) color))))
                  (let ((color (dpb alpha (byte 8 0) color)))
                    (assert-true (find-if (lambda (one) (near-p one color)) drawn) key alpha)))))))

(define-test almighty-lisp-draws-every-color-that-it-names ()
  (assert-draws-every-color-of :almighty-lisp
                               '(:light (128 204) :light-disabled (16) :shade (51 64) :shade-warm (89 102)
                                 :well-shade (153 15))))

;;; --- the Almighty style in the dark ---

;;; --- almighty-dark ---

(defun pale-p (color)
  "True if dark words read better on COLOR than light ones do."
  (> (contrast-ratio color #x000000FF) (contrast-ratio color #xFFFFFFFF)))

(defun face-of (screen id)
  "What SCREEN draws from the first face in the box of ID on: its commands."
  (member core:+command-rounded-gradient+ (commands-over screen id) :key #'first))

(define-test almighty-dark-words-can-be-read-in-the-light-on-what-they-are-drawn-on ()
  (let* ((theme (find-theme :almighty-dark))
         (light (theme-color :face-text theme))
         (dark (theme-setting theme :button-text)))
    (call-with-worded-screens
     :almighty-dark
     (lambda (screen count &rest about)
       (let ((words (words-on-grounds screen :lit t)))
         (assert-true (>= (length words) count) about (length words))
         (dolist (word words)
           (assert-true (>= (least-contrast word) 4.5) about word (least-contrast word))))))
    ;; What each face comes to, at its top and at its foot.
    (flet ((check (screen words &rest contrasts)
             (let ((word (find-if (lambda (word) (and (eql words (first word)) (rest (second word))))
                                  (words-on-grounds screen :lit t))))
               (assert-true word contrasts)
               (loop :for ground :in (second word) :for contrast :in contrasts
                     :do (assert-true (< (abs (- (contrast-ratio words ground) contrast)) 0.25)
                                      contrasts (contrast-ratio words ground))))))
      (loop :for (look words . states) :in `((:secondary ,light (6.2 10.9) (5.3 8.2) (16.1 10.7))
                                             (:primary ,dark (16.2 11.9) (18.6 14.7) (9.1 13.4)))
            :do (let ((screen (show-pressable :almighty-dark look)))
                  (loop :for state :in '(:normal :hover :pressed) :for contrasts :in states
                        :do (hold-at screen :go state)
                            (apply #'check screen words contrasts))))
      (let ((screen (show-pressable :almighty-dark :menu)))
        (click screen :go)
        (key screen core:+key-down+)
        (let ((words (words-on-grounds screen :lit t)))
          (assert-true (find-if (lambda (word) (and (eql dark (first word))
                                                    (< (abs (- (least-contrast word) 13.6)) 0.25)))
                                words))
          (assert-true (find-if (lambda (word) (and (eql light (first word))
                                                    (< (abs (- (least-contrast word) 9.3)) 0.25)))
                                words)))))
    ;; Not enabled, words are dim and can still be made out, on a color of the app's own too.
    (dolist (own '(nil "#ddeeff" "#ffffff" "#203050"))
      (let ((screen (show-one (:almighty-dark)
                      (pressable (:id :go :all 6 :enabled nil :color own) (label "Go" :id :words)))))
        (assert-true (words-on-grounds screen))
        (dolist (word (words-on-grounds screen :lit t))
          (assert-eql (theme-setting theme :dim-text) (first word) own)
          (assert-true (>= (least-contrast word) 2.8) own (least-contrast word)))))))

(define-test almighty-dark-is-pale-where-chosen-and-gray-where-not ()
  (let* ((theme (find-theme :almighty-dark))
         (light (theme-color :face-text theme))
         (dark (theme-setting theme :button-text)))
    (flet ((words (screen id)
             (remove-duplicates (mapcar #'seventh (of-kind core:+command-glyph+ (commands-over screen id)))))
           (has-p (color screen id)
             (find color (commands-over screen id) :key #'seventh)))
      (loop :for (look pale . words) :in `((:primary t ,dark) (:look-button t ,dark) (:toggle t ,dark)
                                           (:secondary nil ,light) (:pressable nil ,light) (:toggle-off nil ,light)
                                           (:segments nil ,light) (:dropdown nil ,light) (:menu nil ,light)
                                           (:checkbox t) (:field nil))
            :do (let ((screen (show-pressable :almighty-dark look)))
                  (dolist (state '(:normal :hover :pressed))
                    (hold-at screen :go state)
                    (assert-eq pale (pale-p (seventh (first (face-of screen :go)))) look state)
                    (when words
                      (assert-equal words (words screen :go) look state)))))
      ;; The marks of what is chosen, and the track of a switch that is on.
      (assert-true (has-p dark (show-pressable :almighty-dark :checkbox) :go))
      (assert-true (has-p dark (show-pressable :almighty-dark :radio) :go))
      (assert-true (has-p (theme-color :diamond-chosen-top theme) (show-pressable :almighty-dark :radio) :go))
      (assert-true (has-p (theme-setting theme :accent) (show-pressable :almighty-dark :switch) :go))
      ;; A tick is dark when its box is not enabled too, for that is pale, and a toggle that is on keeps its
      ;; face and its words.
      (let ((screen (show-one (:almighty-dark)
                      (column (:gap 10)
                        (checkbox "Go" t :id :tick :style :tick :enabled nil)
                        (pressable (:id :on :all 6 :selected t :enabled nil) (label "Go" :id :words))))))
        (assert-true (has-p dark screen :tick))
        (assert-equal (list dark) (words screen :on)))
      ;; In an open menu the row that is chosen is pale and the menu is not.
      (let ((screen (show-pressable :almighty-dark :dropdown)))
        (click screen :go)
        (assert-equal '(nil nil t)
                      (mapcar (lambda (face) (pale-p (seventh face)))
                              (of-kind core:+command-rounded-gradient+ (commands-of screen))))))))

(define-test almighty-dark-has-as-much-light-on-each-face-as-that-can-have ()
  (let ((theme (find-theme :almighty-dark)))
    (labels ((color (key) (theme-color key theme))
             (check-lights (commands lights about)
               ;; The light and the shade are what is drawn first inside the outline, each a part of white or
               ;; of black.
               (let ((drawn (subseq (remove 255 commands :key (lambda (command) (ldb (byte 8 0) (seventh command))))
                                    0 (length lights))))
                 (loop :for (kind nil nil nil nil nil color) :in drawn :for (tint part) :in lights
                       :do (assert-eql core:+command-rect+ kind about)
                           (assert-eql (if (eq tint :light) #xFFFFFF #x000000) (ash color -8) about tint part)
                           (assert-true (<= (abs (- (ldb (byte 8 0) color) (* 255 part))) 1) about tint part))))
             (raised (gloss lip glint far-glint foot)
               `((:light ,gloss) (:light ,lip) (:light ,glint)
                 ,@(and (plusp far-glint) `((:light ,far-glint))) (:shade ,foot)))
             (sunken (gloss lip head)
               `((:light ,gloss) (:light ,lip) (:shade ,head) (:shade ,head)))
             (check (screen id top lights)
               (let ((commands (face-of screen id)))
                 (when top
                   (assert-eql (color top) (seventh (first commands)) id top))
                 (check-lights commands lights (list id top)))))
      (loop :for (look . states)
              :in `((:secondary (:face-light-top ,(raised 0.10 0.24 0.15 0.06 0.35))
                                (:face-light-hover-top ,(raised 0.08 0.32 0.15 0.06 0.35))
                                (:face-light-pressed-top ,(sunken 0.08 0.16 0.45)))
                    (:primary (:face-primary-top ,(raised 0.30 0.30 0.50 0.20 0.20))
                              (:face-primary-hover-top ,(raised 0.50 0.60 0.50 0.20 0.20))
                              (:face-primary-pressed-top ,(sunken 0.30 0.30 0.25)))
                    ;; A color of the app's own that takes dark words has less gloss, and a dark one is lit
                    ;; as a gray face is.
                    (:colored (nil ,(raised 0.12 0.30 0.50 0.20 0.20)) (nil ,(raised 0.20 0.60 0.50 0.20 0.20))
                              (nil ,(sunken 0.12 0.30 0.25)))
                    (:dark (nil ,(raised 0.10 0.24 0.15 0.06 0.35)) (nil ,(raised 0.08 0.32 0.15 0.06 0.35))
                           (nil ,(sunken 0.08 0.16 0.45))))
            :do (let ((screen (show-pressable :almighty-dark look)))
                  (loop :for state :in '(:normal :hover :pressed) :for (top lights) :in states
                        :do (hold-at screen :go state)
                            (check screen :go top lights))))
      ;; Whatever is of the app's own color is darker at its foot, and darker still while it is pressed.
      (dolist (look '(:colored :dark))
        (let* ((screen (show-pressable :almighty-dark look))
               (color (seventh (first (face-of screen :go)))))
          (flet ((darkness (color) (contrast-ratio color #xFFFFFFFF))
                 (foot () (first (last (second (first (words-on-grounds screen)))))))
            (assert-true (> (darkness (foot)) (darkness color)) look)
            (hold-at screen :go :pressed)
            (assert-true (> (darkness (seventh (first (face-of screen :go)))) (darkness color)) look))))
      (let ((screen (show-one (:almighty-dark :height 400f0)
                      (column (:gap 10)
                        (button "Go" :id :off :enabled nil) (button "Go" :id :off-2 :style :secondary :enabled nil)
                        (checkbox "Go" t :id :tick :style :tick)
                        (checkbox "Go" t :id :tick-off :style :tick :enabled nil)
                        (slider 40 0 100 :id :slider :width 200)
                        (slider 40 0 100 :id :line :width 200 :style :line)
                        (slider 40 0 100 :id :line-off :width 200 :style :line :enabled nil)
                        (split (:id :split :height 40 :width 200) (label "L" :id :l) (label "R" :id :r))))))
        (check screen :off :face-primary-disabled-top (raised 0.03 0.06 0.03 0.03 0.15))
        (check screen :off-2 :face-light-disabled-top (raised 0.03 0.06 0.03 0.03 0.15))
        (check screen :tick :face-ink-top (raised 0.20 0.20 0.50 0 0.20))
        (check screen :tick-off :face-ink-disabled-top (raised 0.03 0.06 0.03 0 0.15))
        (check screen :line :face-small-top (raised 0.10 0.24 0.15 0 0.35))
        (check screen :split :face-small-top (raised 0.10 0.24 0.15 0 0.35))
        (check screen :line-off :face-light-disabled-top (raised 0.03 0.06 0.03 0 0.15))
        (hold-at screen :line :hover)
        (check screen :line :face-small-hover-top (raised 0.14 0.32 0.15 0 0.35))
        (hold-at screen :tick :pressed)
        (check screen :tick :face-ink-pressed-top (sunken 0.14 0.14 0.25))
        (pointer screen :up 1 1 :button 0)
        (destructuring-bind (x y w h) (box-of screen :slider)
          (pointer screen :move (+ x (* 0.4 w)) (+ y (/ h 2)))
          (pointer screen :down (+ x (* 0.4 w)) (+ y (/ h 2)) :button 0 :buttons 1)
          (check screen :slider :face-held-top (raised 0.07 0.16 0.15 0.06 0.35))))
      (let ((screen (show-pressable :almighty-dark :menu)))
        (click screen :go)
        (check-lights (member (color :menu-top) (commands-of screen) :key #'seventh)
                      `((:light 0.32) (:light 0.15) (:light 0.06) (:shade 0.35)) :menu))
      ;; A theme with no color for small handles draws them as it does buttons.
      (let ((screen (show-one (:almighty-lisp) (slider 40 0 100 :id :line :width 200 :style :line))))
        (assert-eql (theme-color :face-light-top (find-theme :almighty-lisp))
                    (seventh (first (face-of screen :line))))
        (hold-at screen :line :hover)
        (assert-eql (theme-color :face-light-hover-top (find-theme :almighty-lisp))
                    (seventh (first (face-of screen :line))))))))

(define-test almighty-dark-draws-every-color-that-it-names ()
  (assert-draws-every-color-of :almighty-dark
                               '(:light (26 20 15 77 128 51 36 8) :shade (89 115 38 51 64) :well-shade (153 15))))
