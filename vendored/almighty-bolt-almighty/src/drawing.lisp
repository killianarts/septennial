(defpackage #:almighty-bolt-almighty/drawing
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
  (:export #:+bar-width+
           #:+menu-bar-width+
           #:ink
           #:paper
           #:extra-color
           #:outline
           #:ink-at
           #:draw-stipple-shadow
           #:draw-inner-shade
           #:draw-groove
           #:draw-diamond
           #:draw-diamond-shade
           #:draw-triangle-down
           #:draw-grip
           #:draw-track
           #:draw-ruler
           #:draw-chosen-tab
           #:draw-split-lines
           #:draw-split-grooves))

(in-package #:almighty-bolt-almighty/drawing)

;;; What the Almighty style draws with, from one-point lines: the colors of a theme that are ink and paper,
;;; the grooves, tracks and rulers that something is dragged along, diamonds, and stippled shadows.

(defconstant +bar-width+ 16f0 "How wide a scrollbar is.")

(defconstant +menu-bar-width+ 8f0 "How wide the bar of a long menu is, which shows a place and is not dragged.")

(defun ink (&optional (theme (bolt:current-theme)))
  (bolt:theme-setting theme :text))

(defun paper (&optional (theme (bolt:current-theme)))
  (bolt:theme-setting theme :panel))

(defun extra-color (key &optional fallback (theme (bolt:current-theme)))
  "The color THEME's :EXTRA has for KEY, or FALLBACK, which is what is drawn there if it has none. Ink and
paper alone will not do for a theme whose words are light on the page and dark on what is pressed: such a
theme names the colors that it wants otherwise. The README lists the keys."
  (getf (bolt:theme-extra theme) key fallback))

(defun outline ()
  "The color of the outline of a track, of what is pressed or dragged, and of what floats."
  (extra-color :line (ink)))

(defun ink-at (alpha)
  "The ink, ALPHA of it, 0 to 255."
  (bolt:with-alpha (ink) alpha))

(defun draw-stipple-shadow (canvas x y w h offset)
  (bolt:push-pattern canvas :checkerboard (+ x offset) (+ y offset) w h 0f0 #x00000000 (outline)))

(defun draw-inner-shade (canvas x y w h)
  "The shade of its top and left edges on the floor of something sunk, inside its outline."
  (loop :for (inset alpha key) :in '((1f0 84 :track-shade) (2f0 34 :track-shade-soft))
        :for color := (extra-color key (ink-at alpha))
        :for across := (- w (* 2f0 inset))
        :for down := (- h (* 2f0 inset) 1f0)
        :when (and (plusp across) (plusp down))
          :do (bolt:push-rect canvas (+ x inset) (+ y inset) across 1f0 color)
              (bolt:push-rect canvas (+ x inset) (+ y inset 1f0) 1f0 down color)))

(defun draw-groove (canvas x y w h &key vertical)
  "A line cut into a face: dark, with the light on its far side."
  (bolt:push-rect canvas x y w h (extra-color :groove (ink-at 170)))
  (let ((lit (extra-color :groove-lit (paper))))
    (if vertical
        (bolt:push-rect canvas (+ x w) y 1f0 h lit)
        (bolt:push-rect canvas x (+ y h) w 1f0 lit))))

(defun draw-diamond (canvas cx cy radius color filled)
  (let ((r (max 1 (round radius))))
    (loop :for dy :from (- r) :to r
          :for span := (- r (abs dy))
          :for row-y := (- (+ cy dy) 0.5f0)
          :do (if filled
                  (bolt:push-rect canvas (- cx span) row-y (1+ (* 2 span)) 1f0 color)
                  (progn
                    (bolt:push-rect canvas (- cx span) row-y 1f0 1f0 color)
                    (when (plusp span)
                      (bolt:push-rect canvas (+ cx span) row-y 1f0 1f0 color)))))))

(defun draw-diamond-shade (canvas cx cy radius)
  "The shade of its two upper edges on the floor of a sunk diamond, inside its outline."
  (loop :with r := (round (1- radius))
        :for dy :from (- r) :below 0
        :for span := (- r (abs dy))
        :do (bolt:push-rect canvas (- cx span) (- (+ cy dy) 0.5f0) (1+ (* 2 span)) 1f0
                            (if (< dy (- 2 r))
                                (extra-color :diamond-shade (ink-at 70))
                                (extra-color :diamond-shade-soft (ink-at 18))))))

(defun draw-triangle-down (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (bolt:push-rect canvas (- cx (- 3 i)) (+ cy i) (+ 1 (* 2 (- 3 i))) 1f0 color)))

(defun draw-grip (canvas x y w h)
  "Three grooves across the middle of a scrollbar's thumb, as many as there is room for."
  (let* ((lines (max 0 (min 3 (floor (- h 8f0) 4f0))))
         (top (+ y (ffloor (- h (- (* 4f0 lines) 2f0)) 2f0))))
    (dotimes (i lines)
      (draw-groove canvas (+ x 4f0) (+ top (* 4f0 i)) (- w 8f0) 1f0))))

(defun draw-track (canvas x y w h)
  "The sunken track that something is dragged along."
  (bolt:push-pattern canvas :checkerboard x y w h 0f0 (extra-color :track-fill (paper))
                     (extra-color :track-stipple (bolt:mix-colors (paper) (ink) 0.35)))
  (bolt:push-rounded-stroke canvas x y w h 0f0 1f0 (outline))
  (draw-inner-shade canvas x y w h))

(defun draw-ruler (canvas x y w h filled)
  "The sunken track of a slider, H tall, FILLED points of it, over a ruler's ticks at the quarters."
  (let ((ink (ink)))
    (bolt:push-pattern canvas :checkerboard x y w h 0f0 (paper)
                       (extra-color :slider-stipple (bolt:mix-colors (paper) ink 0.25)))
    (when (> filled 0f0)
      (bolt:push-rect canvas x y filled h (bolt:theme-setting (bolt:current-theme) :thumb)))
    (bolt:push-rounded-stroke canvas x y w h 0f0 1f0 (outline))
    (draw-inner-shade canvas x y w h)
    (dotimes (i 5)
      (bolt:push-rect canvas (+ x (* (max 0f0 (- w 1f0)) (/ i 4f0))) (+ y h 1f0)
                      1f0 (if (evenp i) 5f0 3f0) ink))))

(defun draw-chosen-tab (canvas x y w h)
  "The chosen tab of a bar with a rule, which stands through the rule and opens into the page."
  (let ((line (extra-color :secondary (ink))))
    (bolt:push-rect canvas x y w h (paper))
    (bolt:push-rect canvas x y w 3f0 line)
    (bolt:push-rect canvas x y 1f0 h line)
    (bolt:push-rect canvas (+ x w -1f0) y 1f0 h line)))

(defun draw-split-lines (canvas x y w h &key vertical strong)
  "The line between two panes, in the middle of X, Y, W by H: two hairlines, or a heavy one if STRONG."
  (let ((ink (extra-color (if strong :secondary :rule) (ink)))
        (cx (+ x (/ w 2f0))) (cy (+ y (/ h 2f0))))
    (if vertical
        (if strong
            (bolt:push-rect canvas (- cx 1f0) y 2f0 h ink)
            (progn
              (bolt:push-rect canvas (- cx 1.5f0) y 1f0 h ink)
              (bolt:push-rect canvas (+ cx 0.5f0) y 1f0 h ink)))
        (if strong
            (bolt:push-rect canvas x (- cy 1f0) w 2f0 ink)
            (progn
              (bolt:push-rect canvas x (- cy 1.5f0) w 1f0 ink)
              (bolt:push-rect canvas x (+ cy 0.5f0) w 1f0 ink))))))

(defun draw-split-grooves (canvas cx cy vertical)
  "The grooves of a splitter's handle whose middle is CX, CY, along the way it goes."
  (dolist (at '(-5f0 -1f0 3f0))
    (if vertical
        (draw-groove canvas (- cx 1f0) (+ cy at) 2f0 1f0)
        (draw-groove canvas (+ cx at) (- cy 1f0) 1f0 2f0 :vertical t))))
