(defpackage #:almighty-bolt-almighty/themes
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)))

(in-package #:almighty-bolt-almighty/themes)

;;; White paper, black ink and grays between them. The words of a button are between its outline and the foot
;;; of its face, which wants a point more room than a flat one.
(bolt:define-theme :almighty (:base nil)
  :style :almighty
  :background (bolt:pack-color 242 242 238)
  :text (bolt:pack-color 0 0 0)
  :accent (bolt:pack-color 0 0 0)
  :panel (bolt:pack-color 255 255 255)
  :dim-text (bolt:pack-color 82 82 78)
  :button-text (bolt:pack-color 255 255 255)
  :ring (bolt:pack-color 0 0 0)
  :field-border (bolt:pack-color 0 0 0)
  :field-fill (bolt:pack-color 255 255 255)
  :field-invalid (bolt:pack-color 230 230 224)
  :field-disabled (bolt:pack-color 236 236 232)
  :selection (bolt:pack-color 200 200 194)
  :caret (bolt:pack-color 0 0 0)
  :track (bolt:pack-color 255 255 255)
  :thumb (bolt:pack-color 0 0 0)
  :row-selected (bolt:pack-color 0 0 0)
  :row-hover (bolt:pack-color 226 226 220)
  :scrim (bolt:pack-color 0 0 0 112)
  :tooltip (bolt:pack-color 255 255 255)
  :tooltip-text (bolt:pack-color 0 0 0)
  :button (bolt:pack-color 0 0 0)
  :button-hover (bolt:pack-color 38 38 36)
  :button-pressed (bolt:pack-color 0 0 0)
  :button-disabled (bolt:pack-color 158 158 152)
  :font-name "Times"
  :font-size 14
  :heading-font '("Times" :weight :bold :size 19)
  :button-font '("Times" :weight :bold :size 13)
  :code-font '("Courier" :size 13)
  :radius 0
  :button-padding-x 14
  :button-padding-y 6
  :field-padding-x 6
  :field-padding-y 6
  :row-height 21
  :control-height 22
  :slider-height 24
  :progress-height 14)

;;; :almighty in the colors of almighty-lisp: a blue page, navy fields, and pale blue faces with navy words.
;;; Yellow is what is primary or chosen, and cyan what is live: under the pointer, held, or with the
;;; keyboard. The page's words are light and those on faces dark, so the lines, the light and the faces
;;; cannot be worked out from :text and :panel as they are for :almighty: they are in :EXTRA.
(bolt:define-theme :almighty-lisp (:base :almighty)
  :background "#193cb8"
  :text "#eff6ff"
  :accent "#fce04d"
  :panel "#1c398e"
  :dim-text "#8ec5ff"
  :button-text "#162556"
  :ring "#53eafd"
  :field-border "#090f22"
  :field-fill "#162556"
  :field-invalid "#5c385b"
  :field-disabled "#1a3279"
  :selection "#1447e6"
  :caret "#53eafd"
  :track "#1c398e"
  :thumb "#53eafd"
  :row-selected "#fce04d"
  :row-hover "#0c6cc0"
  :scrim "#090f2299"
  :tooltip "#162556"
  :tooltip-text "#53eafd"
  :button "#fce04d"
  :button-hover "#fff085"
  :button-pressed "#f6c91f"
  :button-disabled "#1c398e"
  :extra '(;; Lines and words.
           :line "#090f22" :rule "#090f22" :secondary "#53eafd" :face-text "#162556"
           ;; Light and shade.
           :light "#ffffff" :light-disabled "#ffffff1a" :shade "#162556" :shade-warm "#733e0a"
           :well-shade "#090f22" :groove "#162556ab" :groove-lit "#ffffffcc"
           :track-shade "#090f228c" :track-shade-soft "#090f2240"
           :diamond-shade "#16255652" :diamond-shade-soft "#16255614"
           ;; Faces: the top of each and its foot.
           :face-light-top "#dbeafe" :face-light-foot "#c3dcff"
           :face-light-hover-top "#cefafe" :face-light-hover-foot "#a2f4fd"
           :face-light-pressed-top "#2fd3ea" :face-light-pressed-foot "#53eafd"
           :face-light-disabled-top "#2b4fc6" :face-light-disabled-foot "#2446bd"
           :face-primary-top "#ffe970" :face-primary-foot "#fad53a"
           :face-primary-hover-top "#fff3a0" :face-primary-hover-foot "#ffe562"
           :face-primary-pressed-top "#e0bb2a" :face-primary-pressed-foot "#eccb40"
           :face-primary-disabled-top "#3457c8" :face-primary-disabled-foot "#2d50c2"
           :face-held-top "#a2f4fd" :face-held-foot "#53eafd"
           :face-ink-top "#fce04d" :face-ink-foot "#efc92c"
           :face-ink-pressed-top "#d9b526" :face-ink-pressed-foot "#e6c336"
           :face-ink-disabled-top "#7d93cf" :face-ink-disabled-foot "#7189c8"
           :menu-top "#e4efff" :menu-foot "#cfe3ff"
           ;; The diamonds of radio buttons: top, above the middle, below it, and foot.
           :diamond-top "#f3f8ff" :diamond-upper "#e3efff" :diamond-lower "#c9dfff" :diamond-foot "#bcd7ff"
           :diamond-chosen-top "#fff6b8" :diamond-chosen-upper "#fff0a0"
           :diamond-chosen-lower "#fce04d" :diamond-chosen-foot "#f3ce30"
           :diamond-pressed-top "#d9b526" :diamond-pressed-upper "#dfbb2b"
           :diamond-pressed-lower "#eed052" :diamond-pressed-foot "#f3d75c"
           :diamond-disabled-top "#2f53c9" :diamond-disabled-upper "#2c50c6"
           :diamond-disabled-lower "#2549bf" :diamond-disabled-foot "#2244ba"
           ;; Checkerboards: what is stippled over the page, :panel or :field-invalid; a track has both.
           :page-stipple "#1839b0" :track-fill "#193cb8" :track-stipple "#162556"
           :slider-stipple "#182d6b" :progress-stipple "#1a3279"
           :field-invalid-stipple "#4a2e55" :field-invalid-border "#ff6468"))

;;; The Almighty style in the dark, in grays that lean a little to blue: a page that is nearly black,
;;; gray faces with light words on what can be pressed, and pale faces with dark words on what is primary or
;;; chosen. The words on faces (:face-text) are light, which is what makes the style light them as dark ones.
(bolt:define-theme :almighty-dark (:base :almighty)
  :background "#191b21"
  :text "#f7fafe"
  :accent "#f7fafe"
  :panel "#22252c"
  :dim-text "#afb4be"
  :button-text "#0c0d11"
  :ring "#ffffff"
  :field-border "#000000"
  :field-fill "#0c0d11"
  :field-invalid "#3b3f49"
  :field-disabled "#1e2026"
  :selection "#515660"
  :caret "#ffffff"
  :track "#0c0d11"
  :thumb "#f7fafe"
  :row-selected "#f7fafe"
  :row-hover "#3b3f49"
  :scrim "#00000099"
  :tooltip "#0c0d11"
  :tooltip-text "#f7fafe"
  :button "#f7fafe"
  :button-hover "#ffffff"
  :button-pressed "#c7ccd6"
  :button-disabled "#3b3f49"
  :extra '(;; Lines and words.
           :line "#000000" :line-disabled "#121318" :rule "#000000" :secondary "#f7fafe" :face-text "#f7fafe"
           ;; Light and shade.
           :light "#ffffff" :shade "#000000" :well-shade "#000000"
           :groove "#000000ab" :groove-lit "#ffffff33"
           :track-shade "#0000008c" :track-shade-soft "#00000040"
           :diamond-shade "#00000052" :diamond-shade-soft "#00000014"
           ;; Faces: the top of each and its foot.
           :face-light-top "#474c56" :face-light-foot "#363a44"
           :face-light-hover-top "#575c66" :face-light-hover-foot "#474c56"
           :face-light-pressed-top "#1b1d23" :face-light-pressed-foot "#272a32"
           :face-light-disabled-top "#272a32" :face-light-disabled-foot "#21232a"
           :face-primary-top "#dde2ec" :face-primary-foot "#c6cbd5"
           :face-primary-hover-top "#f0f5fb" :face-primary-hover-foot "#dbe0ea"
           :face-primary-pressed-top "#adb2bc" :face-primary-pressed-foot "#c0c5cf"
           :face-primary-disabled-top "#2b2e36" :face-primary-disabled-foot "#24272e"
           :face-held-top "#8b909a" :face-held-foot "#70757f"
           :face-ink-top "#ebf0f7" :face-ink-foot "#d3d8e2"
           :face-ink-pressed-top "#b6bbc5" :face-ink-pressed-foot "#c7ccd6"
           :face-ink-disabled-top "#757a84" :face-ink-disabled-foot "#676c76"
           ;; Handles a few points wide, lighter than a button to stand out from the page.
           :face-small-top "#757a84" :face-small-foot "#5e636d"
           :face-small-hover-top "#999ea8" :face-small-hover-foot "#7f848e"
           :menu-top "#3f444e" :menu-foot "#2f323b"
           ;; The diamonds of radio buttons: top, above the middle, below it, and foot.
           :diamond-top "#818690" :diamond-upper "#6e737d" :diamond-lower "#555a64" :diamond-foot "#494e58"
           :diamond-chosen-top "#fafdff" :diamond-chosen-upper "#f0f5fb"
           :diamond-chosen-lower "#d9dee8" :diamond-chosen-foot "#c7ccd6"
           :diamond-pressed-top "#adb2bc" :diamond-pressed-upper "#b6bbc5"
           :diamond-pressed-lower "#cbd0da" :diamond-pressed-foot "#d3d8e2"
           :diamond-disabled-top "#292c34" :diamond-disabled-upper "#272a32"
           :diamond-disabled-lower "#22252c" :diamond-disabled-foot "#21232a"
           ;; Checkerboards: what is stippled over the page, :panel or :field-invalid; a track has both.
           :page-stipple "#16181d" :track-fill "#191b21" :track-stipple "#07070a"
           :slider-stipple "#0e0f13" :progress-stipple "#111217"
           :field-invalid-stipple "#16181d" :field-invalid-border "#afb4be"))

;;; A window whose app gives no theme is drawn in one of these, unless a design system loaded before this one, or
;;; the app, has said otherwise.
(bolt:set-window-themes :light :almighty :dark :almighty-dark :if-set :keep)
