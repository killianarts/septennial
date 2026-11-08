#!/usr/bin/env python3
"""Write a page showing what changed between two renderings of a chart.

    python3 scripts/diff-charts.py OLD.html NEW.html OUT.html
    python3 scripts/diff-charts.py --source data/tishri83.html NEW.html OUT.html

With --source, OLD is the author's own chart (the source the importer
reads) instead of an earlier rendering.  It is not laid out like ours, so it
is compared by content, as the importer reads it: each seder's dates and
readings against our seder row, and the Shabbat festival readings it dates
against our festival rows, which go below the table.  The text of our
occasion labels is not compared with the author's wording, only the dates
and readings.

OUT is NEW with its changes marked: words only in OLD struck through in red,
words only in NEW highlighted in green, and rows only in one of the two
shaded.  A checkbox above the table switches the marks off, leaving the
clean NEW chart, and on again.  Both inputs are pages FORMAT-CHART-HTML
wrote, so a row is found by its first cell and a cell compared word by word.
"""

from __future__ import annotations

import difflib
import re
import sys
from html import escape as html_escape, unescape
from pathlib import Path

ROW_RE = re.compile(r"<tr([^>]*)>(.*?)</tr>", re.S)
CELL_RE = re.compile(r"<t([dh])([^>]*)>(.*?)</t\1>", re.S)
TOKEN_RE = re.compile(r"<[^>]+>|[^<>\s]+\s*")

CSS = """
.diff-bar { position: sticky; top: 0; z-index: 2; background: #fff; padding: 0.5em 0;
  border-bottom: 1px solid #999; display: flex; gap: 1.5em; align-items: center; flex-wrap: wrap; }
.diff-bar label { font-weight: bold; cursor: pointer; }
.diff-bar .count { color: #555; }
th { top: 2.6em; }
ins, del { text-decoration: none; }
body.show-diff ins { background: #cdeccd; }
body.show-diff del { background: #f6cccc; text-decoration: line-through; }
body:not(.show-diff) del { display: none; }
body.show-diff tr.added td { background: #e6f5e6; }
body.show-diff tr.removed td { background: #fbe3e3; text-decoration: line-through; }
body:not(.show-diff) tr.removed { display: none; }
body.show-diff td.changed { outline: 2px solid #d9a441; outline-offset: -2px; }
"""

BAR = """<div class="diff-bar">
<label><input type="checkbox" id="show-diff" checked> Show changes</label>
<span><ins>added</ins> <del>removed</del></span>
<span class="count">{summary}</span>
</div>
<script>
(function () {{
  var box = document.getElementById("show-diff");
  function apply() {{ document.body.classList.toggle("show-diff", box.checked); }}
  box.addEventListener("change", apply);
  apply();
}})();
</script>
"""


def text(html: str) -> str:
    return " ".join(unescape(re.sub(r"<[^>]+>", " ", html)).split())


def parse(path: Path):
    """The head of the page, the body's text before the table, and the rows
    of its tbody as (attributes, [(tag, attributes, inner)])."""
    page = path.read_text(encoding="utf-8")
    body = page[page.index("<tbody>") + 7 : page.index("</tbody>")]
    rows = [(attrs, CELL_RE.findall(inner)) for attrs, inner in ROW_RE.findall(body)]
    return page, rows


def mark(old: str, new: str) -> str:
    """NEW's cell with the words changed from OLD wrapped in <del> and <ins>.
    Markup stays as NEW has it; a tag only OLD has is dropped, except <br>."""
    a, b = TOKEN_RE.findall(old), TOKEN_RE.findall(new)
    out = []
    is_tag = lambda t: t.startswith("<")
    key = lambda tokens: [unescape(t).strip() for t in tokens]
    for op, i1, i2, j1, j2 in difflib.SequenceMatcher(
            None, key(a), key(b), autojunk=False).get_opcodes():
        if op == "equal":
            out.extend(b[j1:j2])
            continue
        gone = "".join(t for t in a[i1:i2] if not is_tag(t))
        if gone.strip():
            out.append(f"<del>{gone}</del>")
        run = []
        for t in b[j1:j2] + [None]:
            if t is not None and not is_tag(t):
                run.append(t)
                continue
            if "".join(run).strip():
                out.append(f"<ins>{''.join(run)}</ins>")
            else:
                out.extend(run)
            run = []
            if t is not None:
                out.append(t)
    return "".join(out)


def render_row(attrs, cells, extra_class=None, changed=None, old_cells=None) -> str:
    if extra_class:
        attrs = re.sub(r'class="([^"]*)"', rf'class="\1 {extra_class}"', attrs) \
            if "class=" in attrs else f'{attrs} class="{extra_class}"'
    out = []
    for k, (tag, cattrs, inner) in enumerate(cells):
        if changed and k in changed:
            inner = mark(old_cells[k][2], inner)
            cattrs = re.sub(r'class="([^"]*)"', r'class="\1 changed"', cattrs) \
                if "class=" in cattrs else f'{cattrs} class="changed"'
        out.append(f"<t{tag}{cattrs}>{inner}</t{tag}>")
    return f"<tr{attrs}>{''.join(out)}</tr>"


def diff_rows(old_rows, new_rows):
    sig = lambda row: text(row[1][0][2]) if row[1] else ""
    html, stats = [], {"changed rows": 0, "added rows": 0, "removed rows": 0}
    matcher = difflib.SequenceMatcher(None, [sig(r) for r in old_rows],
                                      [sig(r) for r in new_rows], autojunk=False)
    for op, i1, i2, j1, j2 in matcher.get_opcodes():
        old, new = old_rows[i1:i2], new_rows[j1:j2]
        if op == "equal":  # the same first cell: the same seder or festival
            pairs = list(zip(old, new))
        else:
            pairs = []
        for o, n in pairs:
            where_o, where_n = layout(o[1]), layout(n[1])
            blank = ("d", "", "")
            # OLD's cells in the places NEW's are: a date cell another row's
            # rowspan covers is in one row and not the other.
            aligned = list(n[1])
            for column, k in where_n.items():
                aligned[k] = o[1][where_o[column]] if column in where_o else blank
            changed = {k for k in range(len(n[1])) if text(aligned[k][2]) != text(n[1][k][2])}
            stats["changed rows"] += bool(changed)
            html.append(render_row(n[0], n[1], changed=changed, old_cells=aligned))
        if not pairs:
            for row in old:
                stats["removed rows"] += 1
                html.append(render_row(row[0], row[1], "removed"))
            for row in new:
                stats["added rows"] += 1
                html.append(render_row(row[0], row[1], "added"))
    return "".join(html), stats


# The author's chart, read as the importer reads it.

IMP = None


def importer():
    """The importer, loaded once: it reads the author's chart, and knows the
    Hebrew calendar."""
    global IMP
    if IMP is None:
        import importlib.util
        path = Path(__file__).with_name("import-shemittah.py")
        spec = importlib.util.spec_from_file_location("import_shemittah", path)
        IMP = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(IMP)
    return IMP


def absolute(month, day, year):
    return importer().absolute(month, day, year)


def date_label(date) -> str:
    month, day, year = date
    return f"{importer().month_name(month, year)} {day}, {year}"


def parse_label(label: str):
    """(month, day, year) of a first line of a date cell in our chart."""
    m = re.match(r"(.+?) (\d+), (\d+)$", label.strip())
    return (importer().MONTH_NUMBERS[m.group(1)], int(m.group(2)), int(m.group(3))) if m else None


def source_chart(path: Path):
    """The sedarim, in the order the chart lists them, and its other dated
    readings, from the author's chart at PATH.

    A seder is {number, verses, title, dates: {1: date, 2: date}, columns}.
    A reading is {cycle, date, occasion, torah, psalms, prophets}, one for
    each Saturday a row with a Torah reading dates.  A row under a seder sharing
    its merged date cell adds to the seder and is left out, as the importer
    leaves it out."""
    imp = importer()
    imp.HTML_PATH = path
    sedarim, readings = [], []
    last_cell = {1: None, 2: None}
    for row in imp.load_chart_rows():
        torah = imp.normalize_scripture(imp.collapse(row[0]))
        if torah == "Seder":
            break  # the tables after the chart
        seder = imp.parse_seder(torah) if torah else None
        columns = {
            "psalms": imp.normalize_scripture(imp.collapse(row[3]), psalms=True),
            "prophets": imp.normalize_scripture(imp.collapse(row[4])),
            **{name: imp.normalize_scripture(imp.collapse(row[idx]))
               for name, idx in imp.PAIRED_COLUMNS}}
        dates = {cycle: imp.parse_dates(row[cycle]) for cycle in (1, 2)}
        if seder:
            number, verses, title = seder
            entry = sedarim[-1] if sedarim and sedarim[-1]["number"] == number else None
            if entry is None:
                entry = {"number": number, "verses": verses, "title": title,
                         "dates": {}, "columns": columns}
                sedarim.append(entry)
            for cycle in (1, 2):
                last_cell[cycle] = row[cycle]
                shabbatot = [d[:3] for d in dates[cycle] if absolute(*d[:3]) % 7 == 6]
                if shabbatot and cycle not in entry["dates"]:
                    entry["dates"][cycle] = shabbatot[0]
            continue
        if not torah:
            continue  # a note, or a haftarah our seder rows show instead
        for cycle in (1, 2):
            if not row[cycle] or row[cycle] == last_cell[cycle]:
                continue
            for month, day, year, occasion in dates[cycle]:
                if absolute(month, day, year) % 7 == 6:
                    readings.append({"cycle": cycle, "date": (month, day, year),
                                     "occasion": occasion, "torah": torah,
                                     "psalms": columns["psalms"],
                                     "prophets": columns["prophets"]})
    return sedarim, readings


def esc(value: str) -> str:
    return html_escape(value, quote=False)


TEXT_COLUMNS = ("psalms", "prophets", "peshat", "luke", "remes", "matthew", "john")


def layout(cells):
    """Where each of a row's eleven columns is among CELLS: a date cell
    another row's rowspan covers is not there, so its column is absent."""
    index, i = {0: 0}, 1
    if i < len(cells) and 'class="date' in cells[i][1]:
        index[1], i = i, i + 1
    index[2], i = i, i + 1
    if i < len(cells) and 'class="date' in cells[i][1]:
        index[3], i = i, i + 1
    index.update({4 + k: i + k for k in range(7)})
    return index


def source_cells(entry, new_cells):
    """ENTRY, a seder of the author's chart, as the cells of one of our rows.
    The summary is the author's chart's one gap, so it is NEW's own."""
    cells, where = list(new_cells), layout(new_cells)
    cells[0] = ("d", "", f'<b>{entry["number"]:03d} – {esc(entry["verses"])}</b><br>'
                          f'<span class="he" dir="rtl" lang="he">{esc(entry["title"])}</span>')
    for column, cycle in ((1, 1), (3, 2)):
        if column not in where:
            continue
        tag, attrs, inner = new_cells[where[column]]
        date = entry["dates"].get(cycle)
        rest = inner.split("<br>", 1)[1] if "<br>" in inner else None
        label = esc(date_label(date)) if date else ""
        cells[where[column]] = (tag, attrs, label if rest is None else f"{label}<br>{rest}")
    for offset, name in enumerate(TEXT_COLUMNS):
        tag, attrs, _ = new_cells[where[4 + offset]]
        cells[where[4 + offset]] = (tag, attrs, esc(entry["columns"][name]))
    return cells


def diff_sedarim(old_entries, new_rows):
    """Our rows with each seder's cells marked against the author's chart."""
    is_seder = lambda row: re.match(r"\d{3} –", text(row[1][0][2]))
    number = lambda row: int(text(row[1][0][2])[:3])
    sequence = [number(r) for r in new_rows if is_seder(r)]
    matcher = difflib.SequenceMatcher(None, [e["number"] for e in old_entries], sequence,
                                      autojunk=False)
    pair = {}
    for op, i1, i2, j1, j2 in matcher.get_opcodes():
        if op == "equal":
            pair.update({j1 + k: old_entries[i1 + k] for k in range(i2 - i1)})
    html, stats, seder_index = [], {"changed rows": 0, "rows missing from the author's chart": 0}, -1
    for attrs, cells in new_rows:
        if not is_seder((attrs, cells)):
            html.append(render_row(attrs, cells))
            continue
        seder_index += 1
        entry = pair.get(seder_index)
        if entry is None:
            stats["rows missing from the author's chart"] += 1
            html.append(render_row(attrs, cells, "added"))
            continue
        old_cells = source_cells(entry, cells)
        changed = {k for k in range(len(cells)) if text(old_cells[k][2]) != text(cells[k][2])}
        stats["changed rows"] += bool(changed)
        html.append(render_row(attrs, cells, changed=changed, old_cells=old_cells))
    return "".join(html), stats


def festival_rows(rows):
    """Our festival rows as (cycle, date, name, torah, psalms, prophets, row)."""
    out = []
    for attrs, cells in rows:
        if "festival" not in attrs:
            continue
        where = layout(cells)
        for column, cycle in ((1, 1), (3, 2)):
            if column not in where:
                continue
            label = text(cells[where[column]][2].split("<br>")[0])
            if label:
                out.append((cycle, parse_label(label), cells, (attrs, cells)))
    return out


def diff_festivals(readings, new_rows, head_cells):
    """A table of the Shabbat festival rows: ours, and those only the author's
    chart dates, marked removed."""
    ours = festival_rows(new_rows)
    ours_keys = {(cycle, date) for cycle, date, _, _ in ours}
    theirs_keys = {(r["cycle"], r["date"]) for r in readings}
    rows = [(cycle, date, "", row) for cycle, date, _, row in ours]
    for r in readings:
        if (r["cycle"], r["date"]) in ours_keys:
            continue
        cells = [("d", "", f'<b>{esc(r["occasion"])}</b>' + (f'<br>{esc(r["torah"])}' if r["torah"] else ""))]
        blank = ("d", "", "")
        date_cell = ("d", ' class="date"', esc(date_label(r["date"])))
        cells += [date_cell if r["cycle"] == 1 else ("d", ' class="date"', ""), blank,
                  date_cell if r["cycle"] == 2 else ("d", ' class="date"', "")]
        cells += [("d", "", esc(r["psalms"])), ("d", "", esc(r["prophets"]))]
        cells += [blank] * (len(head_cells) - len(cells))
        rows.append((r["cycle"], r["date"], "removed", (' class="festival"', cells)))
    rows.sort(key=lambda t: (t[0], absolute(*t[1])))
    html = "".join(render_row(attrs, cells, extra or None)
                   for _, _, extra, (attrs, cells) in rows)
    stats = {"festival rows only in the chart": sum(1 for c, d, _, _ in ours if (c, d) not in theirs_keys),
             "festival rows only in the author's chart": sum(1 for _, _, e, _ in rows if e)}
    return html, stats


SOURCE_NOTE = """<p class="note">Compared with the author's own chart (<code>{source}</code>) as the importer reads it.
Dates and readings are compared; the wording of our occasion labels is not, and the section summaries are ours alone.
The Prophets cells also hold the starred haftarot our chart adds on Shabbatot that keep their seder.</p>"""


def main(argv: list[str]) -> int:
    source = len(argv) == 5 and argv[1] == "--source"
    if source:
        argv = argv[:1] + argv[2:]
    if len(argv) != 4:
        print(__doc__, file=sys.stderr)
        return 2
    old_path, new_path, out_path = map(Path, argv[1:])
    page, new_rows = parse(new_path)
    festivals = ""
    if source:
        entries, readings = source_chart(old_path)
        body, stats = diff_sedarim(entries, new_rows)
        thead = re.search(r"<thead>.*?</thead>", page, re.S).group(0)
        head_cells = CELL_RE.findall(thead)
        rows_html, more = diff_festivals(readings, new_rows, head_cells)
        stats.update(more)
        festivals = (f"<h2>Shabbat festival rows</h2><table>{thead}"
                     f"<tbody>{rows_html}</tbody></table>")
    else:
        _, old_rows = parse(old_path)
        body, stats = diff_rows(old_rows, new_rows)
    summary = ", ".join(f"{n} {name}" for name, n in stats.items() if n) or "no changes"
    head, rest = page.split("<tbody>", 1)
    rest = rest.split("</tbody>", 1)[1]
    rest = rest.replace("</table>", "</table>" + festivals, 1)
    head = head.replace("</style>", CSS + "</style>", 1)
    head = head.replace("<h1>", BAR.format(summary=summary) + "<h1>", 1)
    if source:
        head = head.replace("</p><table>", "</p>" + SOURCE_NOTE.format(source=old_path.name) + "<table>", 1)
    head = re.sub(r"<title>(.*?)</title>", r"<title>\1, changes</title>", head, count=1)
    out_path.write_text(f"{head}<tbody>{body}</tbody>{rest}", encoding="utf-8")
    print(f"wrote {out_path}: {summary}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
