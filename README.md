# cl-hebcal

Common Lisp code for the Hebrew calendar and the Torah readings that follow it:

- **Calendar conversion** between Gregorian, ISO, Julian, Islamic, Hebrew,
  Mayan, French Revolutionary and Old Hindu dates, after Dershowitz and
  Reingold's *Calendrical Calculations*.
- **Sunrise, sunset, candle lighting and havdalah** for any place.
- **The Bet Din Bet El septennial Torah cycle**: 175 sedarim read twice
  every seven years, laid onto any cycle by the author's rules.
- **HTML pages** of the cycle: charts, timelines, calendars and overviews.

The macOS app built on these systems is a separate project, `shemittah`.

## Systems

| System                    | Depends on                   | Contents                                                   |
|---------------------------|------------------------------|------------------------------------------------------------|
| `calendar`                | `almighty-toki`              | Calendar conversions, holidays, solar times, rest days     |
| `shemittah`               | `calendar`, `almighty-toki`  | The sedarim, festival lectionary, charts, Shabbat summaries |
| `shemittah/visualization` | `shemittah`, `almighty-html` | The HTML pages                                             |

Each source file is its own package, such as `calendar/hebrew`. The
`calendar`, `shemittah` and `shemittah/visualization` packages re-export
everything beneath them. The tests use FiveAM.

## Getting started

These steps are for macOS with [Homebrew](https://brew.sh). On Linux,
install SBCL and git with your package manager. On Windows, see
[Windows](#windows) below.

**1. Install SBCL and git.**

```sh
brew install sbcl git
```

**2. Install a newer ASDF.** The project needs ASDF 3.3.4 or later, and
Homebrew's SBCL comes with 3.3.1.

```sh
mkdir -p ~/common-lisp
curl -L -o ~/common-lisp/asdf.lisp https://asdf.common-lisp.dev/archives/asdf.lisp
```

Then add these lines to `~/.sbclrc`:

```lisp
(require :asdf)
(load (merge-pathnames "common-lisp/asdf.lisp" (user-homedir-pathname)))
```

SBCL now prints `WARNING: redefining …` lines when it starts. They're
harmless.

**3. Clone the project.** Run every command after this one from the
project root.

```sh
git clone https://github.com/killianarts/septennial.git
cd septennial
```

**4. Fetch the dependencies into `vendored/`.**

```sh
mkdir vendored
cd vendored
git clone --depth 1 https://github.com/killianarts/almighty-toki.git
git clone --depth 1 https://github.com/killianarts/almighty-html.git
git clone --depth 1 https://gitlab.common-lisp.net/alexandria/alexandria.git
git clone --depth 1 https://github.com/edicl/cl-ppcre.git
git clone --depth 1 https://github.com/edicl/cl-unicode.git
git clone --depth 1 https://github.com/edicl/flexi-streams.git
git clone --depth 1 https://github.com/trivial-gray-streams/trivial-gray-streams.git
git clone --depth 1 https://github.com/rudolfochrist/cl-change-case.git
git clone --depth 1 https://github.com/vindarel/cl-str.git str
git clone --depth 1 https://github.com/lispci/fiveam.git
git clone --depth 1 https://github.com/didierverna/asdf-flv.git
git clone --depth 1 https://github.com/hraban/trivial-backtrace.git
cd ..
```

The last three are needed only for the tests.

**5. Run the tests (optional).**

```sh
sbcl --non-interactive --load scripts/test.lisp
```

Every suite should report `Fail: 0`. Skipped checks are known limits.

**6. Generate the charts.**

```sh
sbcl --non-interactive --load scripts/write-pages.lisp
open doc/shemittah/charts/cycle-5783.html
```

This writes the charts for the cycles beginning in 5783 and 5790 to
`doc/shemittah/charts/`. It writes the timelines, calendars and overviews
for 5741–5860 to `doc/shemittah/timelines/`. To chart any other cycle,
start `sbcl` and give it a year in that cycle:

```lisp
(load "scripts/registry.lisp")
(asdf:load-system "shemittah/visualization")
(shemittah/visualization:write-chart-html (shemittah:shemittah-chart 5797)
                                          "cycle-5797.html")
```

`scripts/registry.lisp` points ASDF at the project and `vendored/`, and
nowhere else. Load it instead of using `vend repl`.

### Windows

Run these in PowerShell. Only steps 1, 2 and 6 differ from the steps above.

**1. Install SBCL and git.** Get the SBCL installer (`.msi`) from
[sbcl.org](https://www.sbcl.org/platform-table.html) and run it. Then
install Git for Windows:

```powershell
winget install --id Git.Git -e
```

Then tell git to leave line endings alone. Its Windows default turns
`LF` into `CRLF`, and one of the tests fails on `CRLF` source files.

```powershell
git config --global core.autocrlf input
```

This setting applies to every repository on the machine. Run it before
you clone. If you already cloned, delete the clones and clone again.
Open a new PowerShell window so that `sbcl` and `git` are on your `PATH`.

**2. Install a newer ASDF.** Write `curl.exe`, not `curl`. In Windows
PowerShell, `curl` is another command.

```powershell
New-Item -ItemType Directory -Force "$HOME\common-lisp"
curl.exe -L -o "$HOME\common-lisp\asdf.lisp" https://asdf.common-lisp.dev/archives/asdf.lisp
```

Then put the same two lines as above in `$HOME\.sbclrc`, which is
`C:\Users\<you>\.sbclrc`:

```powershell
Set-Content "$HOME\.sbclrc" @'
(require :asdf)
(load (merge-pathnames "common-lisp/asdf.lisp" (user-homedir-pathname)))
'@
```

This replaces any `.sbclrc` you already have. If you have one, add the
two lines to it instead. If you set a `HOME` environment variable, SBCL
looks in that folder instead of `C:\Users\<you>`.

**3–5.** Same as above: run the same `git clone`, `cd`, `mkdir` and `sbcl`
commands in PowerShell.

**6. Generate the charts.** Same as above, but open the page with `start`:

```powershell
sbcl --non-interactive --load scripts/write-pages.lisp
start doc\shemittah\charts\cycle-5783.html
```

To run the Python scripts in the [Scripts](#scripts) table, write `py`
in place of `python3`.

## Example

Dates are `(month day year)` lists. Hebrew months count from Nisan, so
Nisan is 1 and Tishri is 7.

```lisp
(load "scripts/registry.lisp")
(asdf:load-system "shemittah")

(calendar:hebrew-from-absolute (calendar:absolute-from-gregorian '(12 12 2026)))
;; => (10 2 5787), 2 Teveth 5787

(shemittah:format-shabbat
 (shemittah:shabbat '(12 12 2026)
   :location (calendar:make-location :latitude 40.7128 :longitude -74.006
                                     :timezone "America/New_York")))
```

```
Shabbat 2 Teveth 5787
  Candles   16:09
  Havdalah  17:14
  Seder 35
  Torah     Genesis 38:1 - 38:30
  Haftarah  Sephardim: I Kings 7:13 - 7:26 Ashkenazim: I Kings 7:40 - 7:50
  Occasion  Shabbat Chanukah
```

Other entry points:

- `shemittah:shemittah-reading`: the readings for a date.
- `shemittah:observance`: a whole run of rest days.
- `shemittah:shemittah-chart`: a cycle's chart.
- `calendar:candle-lighting-for` and `calendar:havdalah-for`: the times
  alone.

## Scripts

| Command                                                     | What it does                                                |
|-------------------------------------------------------------|-------------------------------------------------------------|
| `sbcl --non-interactive --load scripts/test.lisp`           | Runs the tests                                              |
| `sbcl --non-interactive --load scripts/write-pages.lisp`    | Regenerates `doc/shemittah/charts/` and `timelines/`        |
| `python3 scripts/import-shemittah.py`                       | Regenerates `src/shemittah/*-data.lisp` from `data/`        |
| `python3 scripts/diff-charts.py OLD.html NEW.html OUT.html` | Marks the changes between two charts                        |
| `python3 scripts/facade.py PACKAGE:FILE ...`                | Prints a facade package's import and re-export clauses      |

The importer also needs `data/bimodal.html`. That file was removed in
commit `2002cfe`, so the importer won't run until it is restored.

## Layout

```
src/calendar/        conversions, holidays, solar times, rest days
src/shemittah/       the cycle; *-data.lisp files are generated
src/visualization/   the HTML pages and their assets/
tests/               FiveAM suites
data/                copies of the author's charts
doc/shemittah/       generated charts and timelines
scripts/             see above
references/          original sources, kept to test the ports against; read-only
vendored/            dependencies; ignored by git
```

## Sources and licenses

- The calendars are ported from the public-domain code in Dershowitz and
  Reingold, "Calendrical Calculations", *Software—Practice & Experience*
  20(9), 899–928 (1990), and Reingold, Dershowitz and Clamen,
  "Calendrical Calculations, II", ibid. 23(4), 383–404 (1993).
- `src/calendar/solar.lisp` is a port of GNU Emacs's `solar.el` (Reingold
  and Roegel) and is licensed under **GPL-3.0-or-later**.
- The reading chart and festival lectionary come from
  [betemunah.org](https://www.betemunah.org/tishri83.html).
- Everything else is in the public domain.
