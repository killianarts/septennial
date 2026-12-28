# almighty-bolt Almighty

A design system for [almighty-bolt](vendored/almighty-bolt): a style (`src/style.lisp`, drawn with `src/drawing.lisp`) and the themes in it (`src/themes.lisp`). [`README.md`](README.md) says what it looks like and how to use it.

The library's `CLAUDE.md` (`vendored/almighty-bolt/CLAUDE.md`) holds here too: decisions in commit messages, integration tests only and each mutation-checked, commits with `scripts/auto-commit.sh` when `make test` passes, no push without Micah's say-so, one package per file, classic ASDF, `loop` keywords, and `:local-nicknames`. What is different here:

- `vendored/almighty-bolt` is a link to `../almighty-bolt` (`make deps`), so an edit under it is an edit to the library's own checkout, to be tested and committed there. Never delete through it.
- `src/` uses only the library's public package, `almighty-bolt`. What it lacks is a change to the library's styling protocol, not a reach into its internals. The tests may use `almighty-bolt/internals`.
- No design system uses another. What two of them draw alike, each has for itself.
- What every style and theme has to do is checked by the library's `almighty-bolt/test-support/style-checks`; `t/almighty.lisp` calls it for each theme here and adds what is this design system's own.
- The library links this repository in its own `vendored/`, for its examples, its designers, its benchmarks and its tests: after a change to a size or a color here, run `make test` there too, and in the studio.
