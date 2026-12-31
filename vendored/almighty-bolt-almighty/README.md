# almighty-bolt Almighty

A design system: square, glossy faces lit from above, for
[almighty-bolt](https://github.com/killianarts/almighty-bolt), the GUI library
for Common Lisp. The library's own examples, designers and
[studio](https://github.com/killianarts/almighty-bolt-studio) are drawn in it.

- What can be pressed or dragged is a square face with a gloss, a bright lip and
  a dark foot. Pressed, the light is turned over and the words go down with it.
  It casts no shadow on the page.
- Text fields are flat, with a shade inside their top and left edges, and a
  plain bar for a caret. What has the keyboard has one thin line round it.
- Menus are a raised face, and the chosen row of one is dark and glossy.
- What floats has a stippled shadow. Nothing is blurred, and nothing is round.

`:almighty` is light, in black, white and grays. `:almighty-dark` is it on a
page that is nearly black, with gray faces and light words, and pale faces with
dark words for what is primary or chosen. `:almighty-lisp` is it on a blue page,
with navy fields and pale blue faces, yellow for what is primary or chosen and
cyan for what is live.

## Use it

Say where it and the library are in a file called `.vend-registry` at the root
of your project:

```
almighty-bolt https://github.com/killianarts/almighty-bolt.git
almighty-bolt-almighty https://github.com/killianarts/almighty-bolt-almighty.git
```

Name both in your system, and fetch them into `vendored/` with `vend get`
([vend](https://github.com/fosskers/vend) 0.4 or later):

```lisp
(defsystem "my-app"
  :depends-on ("almighty-bolt" "almighty-bolt-almighty")
  ...)
```

Loaded first, it gives windows their themes: `:almighty` when the system is
light, and `:almighty-dark` when it is dark. A part of a window, or all of it,
can be in it by name, and `set-window-themes` says which themes windows are in:

```lisp
(bolt:with-theme (:almighty) ...)
(bolt:set-window-themes :light :almighty :dark :almighty-dark)
```

To see every widget in it, load it with the library's examples and pick it at
the top of the gallery: `(bolt:open-app
'almighty-bolt-examples/gallery:make-gallery :width 960 :height 760)`.

## A theme of your own

```lisp
(bolt:define-theme :blue (:base :almighty) :accent "#1f6fd0")
```

A `:button` color that is not a gray (`:accent` sets it) is drawn as it is on
primary buttons, the chosen row of a menu, ticks, the marks in check boxes and
radio buttons, and switches that are on. The style heeds a theme's
`:caret-style` too.

[The library's
reference](https://github.com/killianarts/almighty-bolt/blob/master/docs/reference.md#themes)
has what else a theme sets.

## Extra colors

The style works out its lines, light, shade and faces from a theme's `:text` and
`:panel`. That suits a theme whose words are the same color everywhere. One with
light words on a dark page and dark words on light faces has to name some colors
itself, in its `:extra`, as `:almighty-lisp` and `:almighty-dark` do. A theme
that leaves one out has the color that is worked out:

- `:face-text`, words and marks on whatever can be pressed. With it, words on
  the page stay `:text`, words that are not enabled are `:dim-text`, and those
  on what is primary or chosen (a primary button, the chosen row of a menu, a
  toggle that is on, the mark in a box) are the theme's `:button-text`. What is
  in a pressable of the app's own color is in whichever of `:text`, `:face-text`
  and `:button-text` reads best there. A checked box has the face of a primary
  button.
- A light `:face-text`, one that reads better on black than on white, says that
  the faces are dark. They then have much less light on them, so that the words
  stay easy to read, and `:shade-warm` is not used; a pressable of the app's own
  color gets darker toward `:shade`, not toward the words. Give such a theme
  pale `:face-primary` and `:face-ink` colors and a dark `:button-text`, as
  `:almighty-dark` has.
- `:line`, the outline of faces, tracks and what floats, and the stipple of
  shadows; `:line-disabled`, the outline of what is not enabled; `:rule`, the
  other borders: dividers, splitters, the rule of tabs, the frames of popovers,
  dialogs and code views, the heads of panels and the bar of a tooltip. Where
  the page is dark, make these dark too: a bright border draws the eye away from
  what is inside it.
- `:secondary`, what is live: a slider's value on a line, a spinner, a splitter
  in hand.
- `:light` and `:light-disabled`, the light on a face; `:shade`, its foot, and
  `:shade-warm`, the same on primary and chosen faces; `:well-shade`, inside a
  field; `:groove` and `:groove-lit`; `:track-shade` and `:track-shade-soft`;
  `:diamond-shade` and `:diamond-shade-soft`. The alpha of a groove's, a track's
  or a diamond's is used as it is; of the others there is as much as the style
  has there.
- The faces, each a `-top` and a `-foot`: `:face-light`, `:face-primary` and
  `:face-ink` (what is chosen, as a tick's box or the row of a menu), and the
  same with `-hover`, `-pressed` or `-disabled` (`:face-light-hover-top`;
  `:face-ink` has no `-hover`), `:face-held` (a thumb or a knob that is being
  dragged) and `:menu`. `:face-small`, and the same with `-hover`, is for
  handles a few points wide, the thumb of a slider on a line and that of a
  splitter; without it they have the colors of `:face-light`.
- The diamonds of radio buttons, `:diamond`, `:diamond-chosen`,
  `:diamond-pressed` and `:diamond-disabled`, each a `-top`, `-upper`, `-lower`
  and `-foot`: the ends of its upper half and of its lower.
- The checkerboards: `:page-stipple` over `:background`, `:slider-stipple` and
  `:progress-stipple` over `:panel`, `:track-stipple` over `:track-fill`, and
  `:field-invalid-stipple` over `:field-invalid`, with `:field-invalid-border`
  round it.

The extras are not worked out from the seeds. A theme based on `:almighty-lisp`
that changes `:accent` must change the face colors too, or its buttons stay
yellow (its `:button-text` is worked out again, black or white, unless it is
given):

```lisp
(bolt:define-theme :my-lisp (:base :almighty-lisp)
  :accent "#ff9f6b" :button-text "#162556"
  :extra '(:face-primary-top "#ffb48a" :face-primary-foot "#f98f58"
           :face-primary-hover-top "#ffc6a5" :face-primary-hover-foot "#ffa678"
           :face-primary-pressed-top "#dd7d48" :face-primary-pressed-foot "#ea8c58"
           :face-ink-top "#ff9f6b" :face-ink-foot "#ee8a55"
           :face-ink-pressed-top "#d67844" :face-ink-pressed-foot "#e48853"
           :diamond-chosen-top "#ffd9c4" :diamond-chosen-upper "#ffc9ad"
           :diamond-chosen-lower "#ff9f6b" :diamond-chosen-foot "#ee8a55"
           :diamond-pressed-top "#d67844" :diamond-pressed-upper "#dc7f4b"
           :diamond-pressed-lower "#ec9a70" :diamond-pressed-foot "#f2a57d"))
```

## A style of your own

The package `almighty-bolt-almighty` exports `almighty-style`.
`(bolt:define-style my-look-style (almighty-bolt-almighty:almighty-style))`
makes a style that draws all that this one does but what it has a method for.

## Work on it

`make deps` puts the library in `vendored/`: a link to the checkout beside this
one (`../almighty-bolt`) if there is one, or else a clone. `make test` compiles
the design system without a warning and works apps drawn in it, with no window.

It is released under the [MIT license](LICENSE).
