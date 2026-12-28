# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

`almighty-toki` is a Common Lisp datetime library that extends an inlined fork of `local-time` with Pendulum-inspired convenience functions. The core type is `toki`, a subclass of `almighty-toki/local-time:timestamp` with no extra slots — all `local-time` generics work on `toki` objects transparently. The `almighty-toki` package re-exports all `local-time` symbols so users only need one package.

**Dependencies**: `uiop` only. `local-time` is inlined, not depended on: its code is `src/local-time.lisp` (package `almighty-toki/local-time`) and its timezone database is `zoneinfo/` at the repo root (found via the `almighty-toki` ASDF system). It is a fork with a DST fix upstream declined (POSIX TZ footer rule after the last transition, LMT before the first). The original license is in `LICENSE-local-time`. The upstream `local-time` package is never loaded, so `toki` subclasses `almighty-toki/local-time:timestamp`, a different class from upstream's `local-time:timestamp`. Write `almighty-toki/local-time:` (not `local-time:`) when naming these symbols.
**Test frameworks**: `lisp-unit2` for almighty-toki; `fiasco` for the inlined local-time's own suite (`t/local-time/`, package `almighty-toki/t/local-time`)

## Build & Test Commands

```bash
# Load the system (from SBCL REPL or Slime/Sly)
(ql:quickload :almighty-toki)

# Run tests
(asdf:test-system :almighty-toki)
```

The ASDF system definition is in `almighty-toki.asd`. Source files live under `src/`, tests under `t/`.

## Architecture

### One Package Per File

Each source file defines its own package (e.g., `almighty-toki/creation`, `almighty-toki/calendar`). A top-level umbrella package in `src/package.lisp` (loaded last) re-exports the full public API from all sub-packages plus all `local-time` symbols.

Sub-packages explicitly `:import-from` only the `local-time` symbols they need. Users who want the full API use the `almighty-toki` package (nickname `at`); users who want a specific module can use the sub-package directly.

### Key Design Decisions

- **`toki` class.** `(defclass toki (local-time:timestamp) ())` — inherits from `local-time:timestamp` with no extra slots. All `local-time` generics work on `toki` objects directly. `(toki 2026 3)` returns a `toki` instance, and `(type-of (toki 2026 3))` returns `toki`. All `almighty-toki` functions return `toki` objects.
- **Immutable by convention.** All functions return new `toki` instances; none mutate.
- **`duration` struct** is the one new type — holds years, months, weeks, days, hours, minutes, seconds, nanoseconds.
- **Day-of-week convention:** `local-time` uses 0=Sunday, 6=Saturday. `almighty-toki` calendar functions use ISO convention (0=Monday, 6=Sunday), configurable via `*first-weekday*`.
- **Duration estimation:** 1 year = 365.25 days, 1 month = 30.436875 days (365.25/12) for approximate conversions.

### Module Map

| File | Package | Purpose |
|------|---------|---------|
| `local-time.lisp` | `almighty-toki/local-time` | Inlined `local-time` fork (loaded first) |
| `creation.lisp` | `almighty-toki/creation` | `tomorrow`, `yesterday`, `toki`, `from-timestamp` |
| `timezone.lisp` | `almighty-toki/timezone` | `in-timezone`, `with-timezone` |
| `arithmetic.lisp` | `almighty-toki/arithmetic` | `add`, `subtract`, `set-timestamp` (wrappers around `adjust-timestamp`) |
| `duration.lisp` | `almighty-toki/duration` | `duration` struct, `toki-`, `toki+`, `in-words`, duration arithmetic |
| `iteration.lisp` | `almighty-toki/iteration` | `span`, `*-span` helpers, `time-loop` macro |
| `predicates.lisp` | `almighty-toki/predicates` | `today?`, `past?`, `leap-year?`, `same-day?`, `between?`, etc. |
| `boundaries.lisp` | `almighty-toki/boundaries` | `start-of`, `end-of`, `next-weekday`, `first-of`, `nth-of` |
| `format.lisp` | `almighty-toki/format` | `to-date`, `to-human`, `to-iso`, etc. |
| `properties.lisp` | `almighty-toki/properties` | `quarter`, `day-of-year`, `age`, `dst?`, etc. |
| `diff-human.lisp` | `almighty-toki/diff-human` | `diff-for-humans` |
| `calendar.lisp` | `almighty-toki/calendar` | `month-calendar`, `format-month`, `format-year`, HTML output |
| `testing.lisp` | `almighty-toki/testing` | `with-frozen-time`, `with-time-travel` |
| `package.lisp` | `almighty-toki` | Umbrella re-export package (loaded last) |

### Implementation Plan

The project is implemented in phases. The detailed plan is in `plans/ALMIGHTY-TOKI-PLAN.md` with per-feature sub-plans in `plans/01-creation.md` through `plans/12-calendar.md`. Design feedback from review is in `FEEDBACK.md`.

**Phase order**: 1) Creation/Timezone/Properties → 2) Arithmetic/Boundaries/Predicates → 3) Duration/Iteration/Human Diffs → 4) Formatting → 5) Calendar → 6) Testing/Time Travel → 7) Polish
