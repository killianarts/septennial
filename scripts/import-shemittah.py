#!/usr/bin/env python3
"""Import the Bet Din Bet El 175-seder table into Lisp data.

Reads the chart at ``data/tishri83.html`` (a copy of
https://www.betemunah.org/tishri83.html) and writes
``src/septennial/readings-data.lisp``.

The chart is the source for every date and every reading.  It marks two
readings read on the same Shabbat with one date cell spanning both rows,
which a CSV export would lose, so merged cells are expanded here.

The one thing it lacks is the section summaries of each seder, which come
from the earlier chart at ``data/bimodal.html`` (a copy of
https://www.betemunah.org/bimodal.html), matched by seder number.
"""

from __future__ import annotations

import re
import sys
from html.parser import HTMLParser
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
HTML_PATH = ROOT / "data" / "tishri83.html"
SUMMARY_PATH = ROOT / "data" / "bimodal.html"
OUT_PATH = ROOT / "src" / "septennial" / "readings-data.lisp"
LECTIONARY_PATH = ROOT / "data" / "festivals.html"
LECTIONARY_OUT = ROOT / "src" / "septennial" / "lectionary-data.lisp"

MONTHS = {
    "nisan": 1,
    "iyar": 2,
    "iyyar": 2,
    "sivan": 3,
    "tammuz": 4,
    "av": 5,
    "ab": 5,
    "elul": 6,
    "ellul": 6,
    "tishri": 7,
    "tishrei": 7,
    "heshvan": 8,
    "cheshvan": 8,
    "kislev": 9,
    "tevet": 10,
    "tebet": 10,
    "shevat": 11,
    "adar": 12,
}

# "I Adar" / "Adar I" = 12, "II Adar" / "Adar II" = 13
MONTH_RE = re.compile(
    r"(?P<prefix>II|I|2|1)?\s*"
    r"(?P<name>Ellul|Elul|Tishri|Tishrei|Heshvan|Cheshvan|Kislev|"
    r"Tevet|Tebet|Shevat|Adar|Nisan|Iyar|Iyyar|Sivan|Tammuz|Av|Ab)"
    r"(?:\s+(?P<suffix>II|I|2|1))?",
    re.I,
)
DATE_RE = re.compile(
    r"(?P<month>"
    r"(?:(?:II|I|2|1)\s+)?"
    r"(?:Ellul|Elul|Tishri|Tishrei|Heshvan|Cheshvan|Kislev|"
    r"Tevet|Tebet|Shevat|Adar|Nisan|Iyar|Iyyar|Sivan|Tammuz|Av|Ab)"
    r"(?:\s+(?:II|I|2|1))?)"
    r"\s+(?P<day>\d{1,2})"
    r"(?:\s*[-–]\s*(?P<day2>\d{1,2}))?"
    r",?\s+(?P<year>\d{4})",
    re.I,
)
SEDER_RE = re.compile(r"^\s*(\d{1,3})\s*[–-]\s*(.*)$", re.S)
HEBREW_RE = re.compile(r"([\u0590-\u05FF].*)$")

# Longest abbreviation first so "Isaiah" wins over "Is" and "I Samuel" over "I Sam".
BOOKS = (
    ("Song of Songs", "Song of Songs"),
    ("1 Maccabees", "1 Maccabees"),
    ("1 Maccab.", "1 Maccabees"),
    ("I Timothy", "1 Timothy"),
    ("I Tim", "1 Timothy"),
    ("Ecclesiastes", "Ecclesiastes"),
    ("Proverbs", "Proverbs"),
    ("Jonah", "Jonah"),
    ("II Chronicles", "II Chronicles"),
    ("I Chronicles", "I Chronicles"),
    ("II Samuel", "II Samuel"),
    ("I Samuel", "I Samuel"),
    ("2 Samuel", "II Samuel"),
    ("1 Samuel", "I Samuel"),
    ("II Kings", "II Kings"),
    ("I Kings", "I Kings"),
    ("2 Kings", "II Kings"),
    ("1 Kings", "I Kings"),
    ("Lamentations", "Lamentations"),
    ("Deuteronomy", "Deuteronomy"),
    ("Zechariah", "Zechariah"),
    ("Zephaniah", "Zephaniah"),
    ("Habakkuk", "Habakkuk"),
    ("Leviticus", "Leviticus"),
    ("Obadiah", "Obadiah"),
    ("Malachi", "Malachi"),
    ("Jeremiah", "Jeremiah"),
    ("Ezekiel", "Ezekiel"),
    ("Genesis", "Genesis"),
    ("Exodus", "Exodus"),
    ("Numbers", "Numbers"),
    ("Isaiah", "Isaiah"),
    ("Joshua", "Joshua"),
    ("Judges", "Judges"),
    ("Psalms", "Psalms"),
    ("Haggai", "Haggai"),
    ("Hosea", "Hosea"),
    ("Micah", "Micah"),
    ("Nahum", "Nahum"),
    ("Amos", "Amos"),
    ("Joel", "Joel"),
    ("Yoel", "Joel"),
    ("Ruth", "Ruth"),
    ("Philippians", "Philippians"),
    ("Colossians", "Colossians"),
    ("1 Timothy", "1 Timothy"),
    ("2 Timothy", "2 Timothy"),
    ("1 Peter", "1 Peter"),
    ("2 Peter", "2 Peter"),
    ("3 John", "3 John"),
    ("2 John", "2 John"),
    ("Matthew", "Matthew"),
    ("Romans", "Romans"),
    ("James", "James"),
    ("Berakhot", "Berakhot"),
    ("Mark", "Mark"),
    ("Luke", "Luke"),
    ("John", "John"),
    ("Acts", "Acts"),
    ("Jude", "Jude"),
    ("Titus", "Titus"),
    ("2 Tim", "2 Timothy"),
    ("1 Tim", "1 Timothy"),
    ("2 Pet", "2 Peter"),
    ("1 Pet", "1 Peter"),
    ("Rom.", "Romans"),
    ("Rom", "Romans"),
    ("Jam.", "James"),
    ("Jas.", "James"),
    ("Phil", "Philippians"),
    ("Col", "Colossians"),
    ("Mt.", "Matthew"),
    ("Mk.", "Mark"),
    ("Lk.", "Luke"),
    ("Jn.", "John"),
    ("Ber.", "Berakhot"),
    ("Mt", "Matthew"),
    ("Mk", "Mark"),
    ("Lk", "Luke"),
    ("Jn", "John"),
    ("Ber", "Berakhot"),
    ("II Sam", "II Samuel"),
    ("I Sam", "I Samuel"),
    ("Deut.", "Deuteronomy"),
    ("Deut", "Deuteronomy"),
    ("Josh.", "Joshua"),
    ("Josh", "Joshua"),
    ("Ezek.", "Ezekiel"),
    ("Ezek", "Ezekiel"),
    ("Ez.", "Ezekiel"),
    ("Zech.", "Zechariah"),
    ("Zech", "Zechariah"),
    ("Zeph.", "Zephaniah"),
    ("Zeph", "Zephaniah"),
    ("Hab.", "Habakkuk"),
    ("Hab", "Habakkuk"),
    ("Hos.", "Hosea"),
    ("Hos", "Hosea"),
    ("Mal.", "Malachi"),
    ("Mal", "Malachi"),
    ("Mic.", "Micah"),
    ("Mic", "Micah"),
    ("Jer.", "Jeremiah"),
    ("Jer", "Jeremiah"),
    ("Obad.", "Obadiah"),
    ("Obad", "Obadiah"),
    ("Lev.", "Leviticus"),
    ("Lev,", "Leviticus"),
    ("Lev", "Leviticus"),
    ("Num.", "Numbers"),
    ("Num", "Numbers"),
    ("Gen.", "Genesis"),
    ("Gen", "Genesis"),
    ("Ex.", "Exodus"),
    ("Ex,", "Exodus"),
    ("Ex", "Exodus"),
    ("Isa.", "Isaiah"),
    ("Is.", "Isaiah"),
    ("Is", "Isaiah"),
    ("Judg.", "Judges"),
    ("Jud", "Judges"),
    ("Ps.", "Psalms"),
    ("Psalm", "Psalms"),
)

_BOOK_RE = "|".join(re.escape(abbrev) for abbrev, _ in BOOKS)
_CANON = {abbrev.lower(): canon for abbrev, canon in BOOKS}

# Optional leading asterisk and wrapping parentheses are kept.
# A semicolon is a chapter:verse colon only when it is not introducing a
# new ch:verse (so "31;5" is 31:5, but "28; 3:12" stays two references).
_SEP = r"(?:[:.]|;(?!\s*\d+\s*[.:]))"
_VERSE = r"\d+[ab]?"
_CITATION_RE = re.compile(
    r"(?P<star>\*)?(?P<opar>\()?(?<![A-Za-z])(?P<book>" + _BOOK_RE + r")"
    r"(?![A-Za-z])(?P<cpar>\))?"
    r"\s*(?P<c1>\d+)(?:\s*" + _SEP + r"\s*(?P<v1>" + _VERSE + r"))?"
    r"(?:\s*[-–—]\s*(?:(?P<c2>\d+)\s*" + _SEP + r"\s*)?(?P<v2>" + _VERSE + r"))?",
    re.I,
)


def collapse(s: str) -> str:
    return re.sub(r"\s+", " ", s).strip()


def _canon_book(abbrev: str) -> str:
    return _CANON[abbrev.lower()]


def _format_citation(star: str, opar: str, book: str, cpar: str,
                     c1: str, v1: str | None,
                     c2: str | None, v2: str | None) -> str:
    name = _canon_book(book)
    prefix = f"{star or ''}{opar or ''}{name}{cpar or ''}"
    if v1 is None:
        if v2 is None:
            return f"{prefix} {c1}"
        if c2 is None:
            return f"{prefix} {c1} - {v2}"
        return f"{prefix} {c1} - {c2}:{v2}"
    start = f"{c1}:{v1}"
    if v2 is None:
        return f"{prefix} {start}"
    end = f"{c2 or c1}:{v2}"
    return f"{prefix} {start} - {end}"


def normalize_scripture(text: str, *, psalms: bool = False) -> str:
    """Spell book names in full and write ranges as BEGINNING - END.

    Surrounding notes (*, +, Sephardim/Ashkenazim, weekday/Shabbat, verse
    counts, parentheticals) are left in place.
    """
    if not text:
        return text
    s = collapse(text)
    if psalms and s[0].isdigit():
        s = "Psalms " + s
    s = _CITATION_RE.sub(
        lambda m: _format_citation(
            m.group("star"), m.group("opar"), m.group("book"), m.group("cpar"),
            m.group("c1"), m.group("v1"), m.group("c2"), m.group("v2"),
        ),
        s,
    )
    s = re.sub(r"\s*=\s*\d+\s*v\.?,?", "", s)
    return collapse(s)


def lisp_string(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def month_number(month_text: str) -> int:
    text = collapse(month_text)
    m = MONTH_RE.fullmatch(text) or MONTH_RE.search(text)
    if not m:
        raise ValueError(f"unrecognized month {month_text!r}")
    name = m.group("name").lower()
    prefix = (m.group("prefix") or "").upper()
    suffix = (m.group("suffix") or "").upper()
    mark = prefix or suffix
    n = MONTHS[name]
    if name == "adar" and mark in {"II", "2"}:
        return 13
    return n



# The Hebrew calendar, enough to tell which dates fall on Shabbat.

MONTH_NAMES = {1: "Nisan", 2: "Iyyar", 3: "Sivan", 4: "Tammuz", 5: "Av", 6: "Elul",
               7: "Tishri", 8: "Heshvan", 9: "Kislev", 10: "Teveth", 11: "Shevat"}
MONTH_NUMBERS = {name: n for n, name in MONTH_NAMES.items()} | {"Adar": 12, "Adar I": 12,
                                                                  "Adar II": 13}


def leap(year: int) -> bool:
    return (7 * year + 1) % 19 < 7


def elapsed_days(year: int) -> int:
    months = (235 * year - 234) // 19
    parts = 12084 + 13753 * months
    days = 29 * months + parts // 25920
    return days + 1 if (3 * (days + 1)) % 7 < 3 else days


def new_year(year: int) -> int:
    ny0, ny1, ny2 = elapsed_days(year - 1), elapsed_days(year), elapsed_days(year + 1)
    correction = 2 if ny2 - ny1 == 356 else 1 if ny1 - ny0 == 382 else 0
    return -1373427 + ny1 + correction


def month_days(month: int, year: int) -> int:
    length = new_year(year + 1) - new_year(year)
    if month in (2, 4, 6, 10, 13) or (month == 12 and not leap(year)):
        return 29
    if (month == 8 and length % 10 != 5) or (month == 9 and length % 10 == 3):
        return 29
    return 30


def absolute(month: int, day: int, year: int) -> int:
    """The R.D. day number of a Hebrew date, as the calendar library counts."""
    last = 13 if leap(year) else 12
    months = (list(range(7, last + 1)) + list(range(1, month))) if month < 7 \
        else list(range(7, month))
    return new_year(year) + day - 1 + sum(month_days(m, year) for m in months)


def month_name(month: int, year: int) -> str:
    if month == 12:
        return "Adar I" if leap(year) else "Adar"
    return "Adar II" if month == 13 else MONTH_NAMES[month]


def parse_dates(cell: str) -> list[tuple[int, int, int, str]]:
    """Return (month, day, year, occasion) for each dated phrase in CELL."""
    if not cell:
        return []
    matches = list(DATE_RE.finditer(cell))
    out = []
    for i, m in enumerate(matches):
        month = month_number(m.group("month"))
        year = int(m.group("year"))
        day = int(m.group("day"))
        end = matches[i + 1].start() if i + 1 < len(matches) else len(cell)
        tail = collapse(cell[m.end() : end])
        occasion = tail.lstrip("–- ")
        days = [day]
        if m.group("day2"):
            days.append(int(m.group("day2")))
        for d in days:
            out.append((month, d, year, occasion))
    return out


def parse_seder(torah: str) -> tuple[int, str, str] | None:
    m = SEDER_RE.match(torah)
    if not m:
        return None
    number = int(m.group(1))
    rest = collapse(m.group(2))
    he = HEBREW_RE.search(rest)
    if he:
        title = he.group(1).strip()
        verses = collapse(rest[: he.start()]).strip(" –-")
    else:
        title = ""
        verses = rest
    # An English gloss may follow the verses: "Genesis 1:1 - 2:3 In the Beginning".
    last_digit = max((i for i, c in enumerate(verses) if c.isdigit()), default=-1)
    if any(c.isalpha() for c in verses[last_digit + 1 :]):
        verses = verses[: last_digit + 1]
    return number, verses, title


class _TableParser(HTMLParser):
    """Collect the chart's rows as lists of {text, rowspan, colspan} cells."""

    BREAKS = {"br", "p", "div", "li"}

    def __init__(self) -> None:
        super().__init__()
        self.rows: list[list[dict]] = []
        self.row: list[dict] | None = None
        self.cell: dict | None = None

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == "tr":
            self.row = []
        elif tag in ("td", "th"):
            self.cell = {
                "text": "",
                "rowspan": int(attrs.get("rowspan") or 1),
                "colspan": int(attrs.get("colspan") or 1),
            }
        elif tag in self.BREAKS and self.cell is not None:
            self.cell["text"] += "\n"

    def handle_endtag(self, tag):
        if tag in ("td", "th") and self.cell is not None:
            self.row.append(self.cell)
            self.cell = None
        elif tag == "tr" and self.row is not None:
            self.rows.append(self.row)
            self.row = None

    def handle_data(self, data):
        if self.cell is not None:
            self.cell["text"] += data


FOOTNOTE_RE = re.compile(r"\[\d+\]")

# Both charts are rearranged into the layout COLLECT reads, that of the CSV
# the first was exported to: the seder, the two dates, then Psalms, Prophets,
# Peshat, Luke, Remes, Matthew and John, then the section summary as an
# eleventh column, SUMMARY_COLUMN.  The summary is the one column the later
# chart lacks; the earlier chart holds it in its third column, and keeps its
# Psalms, Prophets, Peshat and Luke in its fourth to seventh.
SUMMARY_COLUMNS = (0, 1, 3, 4, 5, 6, 7)
SUMMARY_IN_CHART = 2
SUMMARY_COLUMN = 10


def expand_spans(rows: list[list[dict]]) -> list[list[str]]:
    """Lay the table out as a grid, copying each merged cell into every
    position it covers."""
    grid = []
    carried: dict[int, tuple[str, int]] = {}  # column → (text, rows left)
    for cells in rows:
        out: list[str] = []
        pending = iter(cells)
        col = 0
        while True:
            if col in carried:
                text, left = carried.pop(col)
                if left > 1:
                    carried[col] = (text, left - 1)
                out.append(text)
                col += 1
                continue
            cell = next(pending, None)
            if cell is None:
                break
            text = FOOTNOTE_RE.sub("", cell["text"]).strip()
            for k in range(cell["colspan"]):
                value = text if k == 0 else ""
                if cell["rowspan"] > 1:
                    carried[col] = (value, cell["rowspan"] - 1)
                out.append(value)
                col += 1
        grid.append(out)
    return grid


def chart_rows(path: Path) -> list[list[dict]]:
    parser = _TableParser()
    parser.feed(path.read_bytes().decode("cp1252"))
    return expand_spans(parser.rows)


def load_chart_rows() -> list[list[str]]:
    """The chart's rows, in the layout COLLECT reads and with no summary."""
    return [(row + [""] * 10)[:10] + [""] for row in chart_rows(HTML_PATH)]


def load_summaries() -> dict[int, str]:
    """Each seder's section summary, from the earlier chart."""
    rows = []
    for row in chart_rows(SUMMARY_PATH):
        row = row + [""] * (8 - len(row))
        rows.append([row[i] for i in SUMMARY_COLUMNS] + ["", "", ""]
                    + [row[SUMMARY_IN_CHART]])
    sedarim, _ = collect(rows)
    return {n: seder.get("summary", "") for n, seder in sedarim.items()}


def dedupe(occurrences: list[dict]) -> list[dict]:
    """Drop exact repeats, which expanding merged cells produces."""
    seen = set()
    out = []
    for rec in occurrences:
        key = tuple(sorted(rec.items()))
        if key not in seen:
            seen.add(key)
            out.append(rec)
    return out


PAIRED_COLUMNS = (
    ("peshat", 5),
    ("luke", 6),
    ("remes", 7),
    ("matthew", 8),
    ("john", 9),
)


def collect(rows: list[list[str]]):
    sedarim: dict[int, dict] = {}
    occurrences: list[dict] = []
    seder_dates = {1: None, 2: None}
    for row in rows[1:]:
        while len(row) < 10:
            row.append("")
        torah = normalize_scripture(collapse(row[0]))
        psalms = normalize_scripture(collapse(row[3]), psalms=True)
        prophets = normalize_scripture(collapse(row[4]))
        paired = {
            name: normalize_scripture(collapse(row[idx]))
            for name, idx in PAIRED_COLUMNS
        }
        summary = (normalize_scripture(collapse(row[SUMMARY_COLUMN]))
                   .lstrip("–- ") if len(row) > SUMMARY_COLUMN else "")
        seder = parse_seder(torah) if torah else None
        kind = "seder" if seder else ("festival" if torah else "note")
        if seder:
            number, verses, title = seder
            if number not in sedarim:
                sedarim[number] = {
                    "number": number,
                    "verses": verses,
                    "title": title,
                    "psalms": psalms,
                    "prophets": prophets,
                    "summary": summary,
                    **paired,
                }
        for cycle, cell in ((1, row[1]), (2, row[2])):
            if seder:
                seder_dates[cycle] = cell
            elif cell and cell == seder_dates[cycle]:
                # A reading under a seder, sharing its merged date cell: an
                # addition to the seder, not a festival of its own.
                continue
            for month, day, year, occasion in parse_dates(cell):
                if seder and absolute(month, day, year) % 7 != 6:
                    continue  # a seder is read on Shabbat; this date is a label
                rec = {
                    "kind": kind,
                    "cycle": cycle,
                    "month": month,
                    "day": day,
                    "year": year,
                    "occasion": occasion,
                    "torah": torah if kind != "seder" else None,
                    "psalms": psalms,
                    "prophets": prophets,
                    "seder": None,
                    **paired,
                }
                if seder:
                    number, verses, title = seder
                    rec["seder"] = number
                    rec["kind"] = "seder"
                    rec["verses"] = verses
                    rec["title"] = title
                    rec["torah"] = verses
                    if number not in sedarim:
                        sedarim[number] = {
                            "number": number,
                            "verses": verses,
                            "title": title,
                            "psalms": psalms,
                            "prophets": prophets,
                            **paired,
                        }
                occurrences.append(rec)
    return sedarim, occurrences


def write_lisp(sedarim: dict[int, dict], occurrences: list[dict]) -> None:
    lines = [
        ";;;; readings-data.lisp --- Bet Din Bet El 175-seder table.",
        ";;;;",
        ";;;; Generated by scripts/import-shemittah.py",
        ';;;; from data/tishri83.html, with the summaries of data/bimodal.html.',
        ';;;; Do not edit by hand.',
        "",
        "(uiop:define-package #:septennial/readings-data",
        "  (:use #:cl)",
        "  (:export #:*shemittah-seder-table*",
        "           #:*shemittah-occurrences*))",
        "",
        "(in-package #:septennial/readings-data)",
        "",
        "(defparameter *shemittah-seder-table*",
        "  #(",
        "    nil",
    ]
    for n in range(1, 176):
        s = sedarim[n]
        extras = "".join(
            " :{k} {v}".format(k=name, v=lisp_string(s.get(name, "")))
            for name, _ in PAIRED_COLUMNS
        )
        lines.append(
            "    (:number {n} :verses {verses} :title {title}"
            " :psalms {psalms} :prophets {prophets}{extras}"
            " :summary {summary})".format(
                n=n,
                summary=lisp_string(s.get("summary", "")),
                verses=lisp_string(s["verses"]),
                title=lisp_string(s["title"]),
                psalms=lisp_string(s["psalms"]),
                prophets=lisp_string(s["prophets"]),
                extras=extras,
            )
        )
    lines.append("    )")
    lines.append('  "The 175 sedarim, indexed by number: a plist of each one\'s readings.")')
    lines.append("")
    lines.append("(defparameter *shemittah-occurrences*")
    lines.append("  '(")
    for rec in occurrences:
        kind = rec["kind"]
        if kind == "note" and not rec["occasion"] and not rec["torah"]:
            continue
        parts = [
            "    (:kind :{}".format(kind),
            ":cycle {}".format(rec["cycle"]),
            ":date ({month} {day} {year})".format(**rec),
        ]
        if rec.get("seder"):
            parts.append(":seder {}".format(rec["seder"]))
        if rec.get("occasion"):
            parts.append(":occasion {}".format(lisp_string(rec["occasion"])))
        if rec.get("torah") and kind != "seder":
            parts.append(":torah {}".format(lisp_string(rec["torah"])))
        if rec.get("psalms") and kind != "seder":
            parts.append(":psalms {}".format(lisp_string(rec["psalms"])))
        if rec.get("prophets") and kind != "seder":
            parts.append(":prophets {}".format(lisp_string(rec["prophets"])))
        if kind != "seder":
            for name, _ in PAIRED_COLUMNS:
                if rec.get(name):
                    parts.append(":{k} {v}".format(
                        k=name, v=lisp_string(rec[name])))
        lines.append(" ".join(parts) + ")")
    lines.append("    )")
    lines.append('  "Every dated entry of the author\'s chart, 28 Elul 5782 to 6 Tishri 5790.")')
    lines.append("")
    OUT_PATH.write_text("\n".join(lines) + "\n", encoding="utf-8")


# The festival lectionary.
#
# data/festivals.html is a copy of https://betemunah.org/festivals.html: one
# row per occasion, with the Torah reading (main portion, the aliyot marked
# (1)..(7), and the maftir marked (M)) and the haftarah, which may come with
# a psalm and with Sephardi and Ashkenazi variants.

ALIYAH_RE = re.compile(r"\((\d)\)\s*(.*?)\s*(?=\(\d\)|\(M\)|$)")


def paragraphs(cell: str) -> list[str]:
    """CELL's paragraphs, whitespace collapsed.  A label ending in a colon
    joins the paragraph after it, as do runs of words with no reference."""
    parts = [collapse(p) for p in re.split(r"\n\s*\n", cell)]
    out: list[str] = []
    for part in (p for p in parts if p):
        if out and (out[-1].endswith((":", "&"))
                    or not (re.search(r"\d", out[-1]) or re.search(r"\d", part))):
            out[-1] = f"{out[-1]} {part}"
        else:
            out.append(part)
    return out


def book_of(reference: str) -> str | None:
    m = _CITATION_RE.search(reference)
    return _canon_book(m.group("book")) if m else None


def with_book(reference: str, book: str | None) -> str:
    """REFERENCE with BOOK in front when it starts with a bare chapter:verse."""
    if book and re.match(r"\d+\s*:", reference):
        reference = f"{book} {reference}"
    return normalize_scripture(reference)


def parse_torah_cell(cell: str) -> tuple[str, list[str], str]:
    """(main portion, aliyot, maftir) from a lectionary Torah cell."""
    text = collapse(cell)
    head, _, maftir = text.partition("(M)")
    main, _, aliyot_text = head.partition("(1)")
    main = re.sub(r"^(Shabbat|Weekday):\s*", "", main.strip())
    book = book_of(main)
    aliyot = [with_book(m.group(2), book)
              for m in ALIYAH_RE.finditer("(1)" + aliyot_text) if m.group(2)]
    return normalize_scripture(main), aliyot, with_book(maftir.strip(), book)


def collect_lectionary() -> list[dict]:
    parser = _TableParser()
    parser.feed(LECTIONARY_PATH.read_bytes().decode("cp1252"))
    entries = []
    for row in expand_spans(parser.rows)[1:]:
        row = row + [""] * (4 - len(row))
        occasion = collapse(row[0])
        if not occasion or not collapse(row[1]):
            continue
        torah, aliyot, maftir = parse_torah_cell(row[1])
        haftarah = [normalize_scripture(p)
                    for p in paragraphs(row[2]) + paragraphs(row[3])]
        psalms = [p for p in haftarah if re.match(r"Psalms? ", p)]
        entries.append({
            "occasion": occasion,
            "torah": torah,
            "aliyot": aliyot,
            "maftir": maftir,
            "psalms": psalms[0] if psalms else "",
            "haftarah": [p for p in haftarah if p not in psalms],
        })
    return entries


def write_lectionary(entries: list[dict]) -> None:
    def strings(items):
        return "(" + " ".join(lisp_string(i) for i in items) + ")"
    lines = [
        ";;;; lectionary-data.lisp --- The festival Torah lectionary.",
        ";;;;",
        ";;;; Generated by scripts/import-shemittah.py from data/festivals.html,",
        ";;;; a copy of https://betemunah.org/festivals.html.  Do not edit by hand.",
        "",
        "(uiop:define-package #:septennial/lectionary-data",
        "  (:use #:cl)",
        "  (:export #:*festival-lectionary*))",
        "",
        "(in-package #:septennial/lectionary-data)",
        "",
        "(defparameter *festival-lectionary*",
        "  '(",
    ]
    for e in entries:
        lines.append(
            "    (:occasion {o}\n     :torah {t}\n     :aliyot {a}\n"
            "     :maftir {m} :psalms {p}\n     :haftarah {h})".format(
                o=lisp_string(e["occasion"]), t=lisp_string(e["torah"]),
                a=strings(e["aliyot"]), m=lisp_string(e["maftir"]),
                p=lisp_string(e["psalms"]), h=strings(e["haftarah"])))
    lines += [
        "    )",
        '  "The author\'s festival lectionary, one plist per occasion with :OCCASION,',
        ":TORAH, :ALIYOT, :MAFTIR, :PSALMS and :HAFTARAH (a list of alternatives).\")",
        "",
    ]
    LECTIONARY_OUT.write_text("\n".join(lines) + "\n", encoding="utf-8")


def main() -> int:
    for path in (HTML_PATH, SUMMARY_PATH, LECTIONARY_PATH):
        if not path.exists():
            print("missing", path, file=sys.stderr)
            return 1
    sedarim, occurrences = collect(load_chart_rows())
    occurrences = dedupe(occurrences)
    summaries = load_summaries()
    for number, seder in sedarim.items():
        seder["summary"] = summaries.get(number, "")
    missing = [n for n in range(1, 176) if n not in sedarim]
    if missing:
        print("missing sedarim", missing, file=sys.stderr)
        return 1
    write_lisp(sedarim, occurrences)
    lectionary = collect_lectionary()
    write_lectionary(lectionary)
    print(f"wrote {LECTIONARY_OUT.relative_to(ROOT)}: {len(lectionary)} occasions")
    seder_occ = [o for o in occurrences if o["kind"] == "seder"]
    fest_occ = [o for o in occurrences if o["kind"] == "festival"]
    print(
        f"wrote {OUT_PATH.relative_to(ROOT)}: "
        f"{len(sedarim)} sedarim, {len(seder_occ)} seder dates, "
        f"{len(fest_occ)} festival dates, {len(occurrences)} total dated rows"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
