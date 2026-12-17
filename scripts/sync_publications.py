"""Sync Papers/ in the Obsidian vault with rjhpubs.bib.

The bib file is read as it is now, committed or not. Each entry is read directly from rjhpubs.bib (title, authors, type,
details, year, doi), formatted as the website's sync_bib_fields.R does. If the
website (~/git/robjhyndman.com/publications) has a page with that bibkey, the
page adds what the bib lacks: abstract, pdf, topics, page link, GitHub, arXiv,
and a hand-set category (e.g. Editorials). Articles, Conference proceedings,
Working papers and Miscellaneous are kept; books, chapters, reviews and
theses are not. The script:

- matches each paper to its note by the note's `bibkey`. A note without one (or
  whose key has left the bib) is matched by title, alias, website URL or GitHub
  repo, and then given the key;
- adds a note for each paper not yet in Papers/;
- for notes with a `type` other than draft, refreshes the
  fields that come from the bib (authors, type, outlet, details, year, doi, pdf,
  arxiv; an existing outlet is kept unless the type changes), and moves a submitted or revising working paper to `published` once it is
  published. Website extras (url, topics, github, online, jstor, and the
  abstract as the note text) are added only where the note lacks them, so a
  paper added before its website page exists gets them once the page appears.
  Hand-written notes (no `type`, or `type: draft`) only get their authors and
  `bibkey`, and a `url` if they lack one.
  Other properties and the note text are left alone.

Entries missing a title, author or year are reported and skipped.
Authors with a People note are linked; Rob is written as RJH. The bib always wins
for author lists: put different spellings in publications_people_map.yml.
Run by `make` (through sync_all.py), or by hand:
  /usr/bin/python3 -I sync_publications.py [--apply] [-v]
Dry run by default; --apply writes the notes.
"""
import difflib
import html
import os
import pathlib
import re
import sys

import yaml

CV = pathlib.Path(__file__).resolve().parents[1]
VAULT = pathlib.Path(os.environ.get("VAULT_DIR", pathlib.Path.home() / "Obsidian"))
SITE = pathlib.Path(os.environ.get("WEBSITE_DIR", pathlib.Path.home() / "git/robjhyndman.com")) / "publications"

sys.path.insert(0, str(VAULT / ".claude/scripts"))  # fm.py is shared with the vault's own scripts
import fm

KEEP = {"Articles": "article", "Conference proceedings": "conference paper",
        "Working papers": "working paper", "Miscellaneous": "miscellaneous"}
STATUS = {"Articles": "published", "Conference proceedings": "published",
          "Working papers": "submitted", "Miscellaneous": "published"}

# Website spelling -> People note name, where they differ.
PEOPLE_ALIASES = yaml.safe_load(open(pathlib.Path(__file__).with_name("publications_people_map.yml")))


def read_cv(name):
    """Current contents of a file in the CV repo."""
    return (CV / name).read_text(encoding="utf-8")


def check_size(name, entries, notes):
    """Stop if a bib file has far fewer entries than there are notes made from it."""
    if entries < 0.8 * notes or not entries:
        sys.exit(f"ERROR: {name} has only {entries} entries for {notes} notes; nothing synced")


def norm(s):
    s = html.unescape(s).replace("’", "'").replace("‘", "'").lower()
    s = re.sub(r"[^a-z0-9]+", " ", s)
    return s.strip()


def name_key(s):
    s = norm(s)
    parts = s.split()
    return " ".join([parts[0], parts[-1]]) if len(parts) > 1 else s


# Sentence-case filenames for titles the website gives in title case.
RENAME = {
    "Cycles and synchrony in the Collared Lemming (Dicrostonyx groenlandicus) in Arctic North America":
        "Cycles and synchrony in the collared lemming (Dicrostonyx groenlandicus) in Arctic North America",
    "Dynamic Algorithm Selection for Pareto Optimal Set Approximation":
        "Dynamic algorithm selection for Pareto optimal set approximation",
    "FFORMA - Feature-based Forecast Model Averaging": "FFORMA - Feature-based forecast model averaging",
    "Probabilistic Energy Forecasting - Global Energy Forecasting Competition 2014 and Beyond":
        "Probabilistic energy forecasting - Global Energy Forecasting Competition 2014 and beyond",
    "LoMEF - A Framework to Produce Local Explanations for Global Model Time Series Forecasts":
        "LoMEF - A framework to produce local explanations for global model time series forecasts",
    "A Look at the Evaluation Setup of the M5 Forecasting Competition":
        "A look at the evaluation setup of the M5 forecasting competition",
    "Monash Time Series Forecasting Archive": "Monash time series forecasting archive",
    "MSTL - A Seasonal-Trend Decomposition Algorithm for Time Series with Multiple Seasonal Patterns":
        "MSTL - A seasonal-trend decomposition algorithm for time series with multiple seasonal patterns",
}


def filename(title):
    t = _filename(title)
    return RENAME.get(t, t)


def _filename(title):
    t = html.unescape(title)
    t = re.sub(r"\s*:\s*", " - ", t)
    t = re.sub(r'[\\/?*"<>|#^\[\]]', "", t)
    t = t.replace("  ", " ").strip()
    return t


def strip_html(s):
    s = re.sub(r"<[^>]+>", "", s)
    return html.unescape(s).strip()


# ---- rjhpubs.bib (parsing and formatting follow the website's sync_bib_fields.R)

def _braced(text, i):
    depth = 0
    for j in range(i, len(text)):
        if text[j] == "{":
            depth += 1
        elif text[j] == "}":
            depth -= 1
            if depth == 0:
                return text[i + 1:j], j + 1
    return text[i + 1:], len(text)


def _fields(raw):
    f, pos = {}, 0
    field = re.compile(r"([A-Za-z][A-Za-z0-9-]*)\s*=\s*")
    while (m := field.search(raw, pos)):
        start = m.end()
        if raw[start:start + 1] == "{":
            f[m.group(1).lower()], pos = _braced(raw, start)
        else:
            v = re.match(r"[^,\n}]+", raw[start:])
            if not v:
                break
            f[m.group(1).lower()] = v.group(0).strip()
            pos = start + v.end()
    return f


def parse_bib(text):
    starts = [m.start() for m in re.finditer(r"(?m)^@[A-Za-z]+\{", text)]
    out = {}
    for s, e in zip(starts, starts[1:] + [len(text)]):
        chunk = text[s:e]
        m = re.match(r"@([A-Za-z]+)\{\s*([^,]+),", chunk)
        if not m:
            continue
        f = _fields(chunk[m.end():])
        f[".type"] = m.group(1).lower()
        out[m.group(2).strip()] = f
    return out


def unlatex(s):
    s = s.replace("``", '"').replace("''", '"').replace("\\&", "&").replace("\\$", "$")
    s = re.sub(r"\\[a-zA-Z]+\s*\{([^}]*)\}", r"\1", s)
    return re.sub(r"[{}]", "", s).replace("~", " ")


def _pages(p):
    return re.sub(r"(\d)-{1,2}(\d)", "\\1\u2013\\2", p)


def bib_details(e):
    t = e[".type"]
    if t in ("article", "review") and e.get("journal"):
        out = f"<em>{unlatex(e['journal'])}</em>"
        if e.get("volume"):
            out += f" <b>{e['volume']}</b>" + (f"({e['number']})" if e.get("number") else "")
        if e.get("pages"):
            out += f", {_pages(e['pages'])}"
        return out
    if t in ("inbook", "incollection", "inproceedings") and e.get("booktitle"):
        booktitle = re.sub(r"\.$", "", unlatex(e["booktitle"]))
        out = f"<em>{booktitle}</em>"
        if e.get("editor"):
            eds = [n.strip() for n in re.split(r"\s+and\s+", unlatex(e["editor"]))]
            out += ", " + ("ed. " if len(eds) == 1 else "eds. ") + (
                " and ".join(eds) if len(eds) <= 2 else ", ".join(eds[:-1]) + " and " + eds[-1])
        if e.get("chapter"):
            out += f", Chapter {e['chapter']}"
        if e.get("pages"):
            out += (", pp. " if re.search("[-\u2013]", e["pages"]) else ", p. ") + _pages(e["pages"])
        if e.get("publisher"):
            out += ". " + unlatex(e["publisher"])
        if e.get("address"):
            out += ", " + unlatex(e["address"])
        return out
    return None


def bib_authors(raw):
    names = []
    for n in re.split(r"\s+and\s+", unlatex(raw)):
        n = n.strip()
        m = re.match(r"^([^,]+),\s*(.+)$", n)
        names.append(f"{m.group(2)} {m.group(1)}" if m else n)
    return ", ".join(names)


CATEGORY = {"article": "Articles", "review": "Book reviews", "inbook": "Book chapters",
            "incollection": "Book chapters", "inproceedings": "Conference proceedings",
            "phdthesis": "PhD thesis", "techreport": "Working papers", "unpublished": "Working papers"}


def category(bibtype, site_category):
    """The website's category if still consistent with the bib type, else one from the type."""
    allowed = {CATEGORY.get(bibtype, "Miscellaneous")}
    if bibtype == "article":
        allowed |= {"Editorials", "Miscellaneous"}
    return site_category if site_category in allowed else CATEGORY.get(bibtype, "Miscellaneous")


def site_pages():
    """bibkey -> (path, front matter, body) for the website's publication pages."""
    out = {}
    if not SITE.is_dir():
        return out
    for p in sorted(SITE.glob("*/index.md")) + sorted(SITE.glob("*/index.qmd")) + \
            sorted(SITE.glob("*.md")) + sorted(SITE.glob("*.qmd")):
        m = re.match(r"---\n(.*?)\n---\n?(.*)", p.read_text(), re.S)
        if not m:
            continue
        meta = yaml.safe_load(m.group(1)) or {}
        if meta.get("bibkey"):
            out.setdefault(str(meta["bibkey"]), (p, meta, m.group(2).strip()))
    return out


def entries(bib):
    """(bibkey, website page or None, merged metadata, abstract) for each paper to keep."""
    pages = site_pages()
    for key, e in bib.items():
        if e[".type"] == "book":
            continue
        missing = [k for k in ("title", "author", "year") if not e.get(k, "").strip()]
        if missing:
            print(f"CHECK: bib entry '{key}' skipped; it has no {' or '.join(missing)}")
            continue
        p, meta, body = pages.get(key, (None, {}, ""))
        meta = dict(meta)
        meta["title"] = " ".join(unlatex(e["title"]).replace("--", "\u2013").split())
        meta["author"] = bib_authors(e["author"])
        if bib_details(e):
            meta["details"] = bib_details(e)
        if e.get("doi"):
            meta["doi"] = e["doi"].strip()
        if not meta.get("date") or not str(meta["date"]).startswith(e["year"].strip()):
            meta["date"] = f"{e['year'].strip()}-01-01"
        meta["categories"] = category(e[".type"], meta.get("categories"))
        if meta["categories"] not in KEEP:
            continue
        yield key, p, meta, body


# Website entries that are earlier/other versions of a paper already in Papers/.
SKIP = {"oddnet": "Anomaly detection in dynamic graphs - Extreme value modelling of feature residuals"}


REFRESH = ("bibkey", "authors", "type", "outlet", "details", "year", "doi", "pdf", "arxiv")


def existing_notes(bib):
    """(bibkey -> note, title or slug -> note). The second covers only notes without a key in the bib."""
    keyed, out = {}, {}
    for p in (VAULT / "Papers").glob("*.md"):
        data, _, _ = fm.split(p.read_text())
        key = (data or {}).get("bibkey")
        if key in bib:
            if key in keyed:
                print(f"CHECK: bibkey '{key}' is in two notes: '{keyed[key]}' and '{p.stem}'")
            keyed[key] = p.stem
            continue
        out[norm(p.stem)] = p.stem
        for a in (data or {}).get("aliases") or []:
            out[norm(a)] = p.stem
        for k in ("url", "github"):
            v = (data or {}).get(k)
            if v:
                out[slug(v)] = p.stem
    return keyed, out


def slug(v):
    """Last path component of a URL or repo, without extension."""
    return "@" + re.sub(r"\.html$", "", str(v).rstrip("/").split("/")[-1]).lower()


def people():
    out = {}
    for p in (VAULT / "People").glob("*.md"):
        out[name_key(p.stem)] = p.stem
        data, _, _ = fm.split(p.read_text())
        for a in (data or {}).get("aliases") or []:
            out[name_key(a)] = p.stem
    return out


def split_authors(s):
    s = s.replace(" and ", ", ")
    return [a.strip() for a in s.split(",") if a.strip()]


def build(bibkey, p, meta, body, page, ppl, unmatched):
    title = str(meta["title"])
    authors = []
    for a in split_authors(str(meta["author"])):
        a = re.sub(r"\s+", " ", a).strip()
        a = PEOPLE_ALIASES.get(a.replace(".", ""), a)
        if norm(a) in ("rob j hyndman", "rob hyndman", "r j hyndman"):
            authors.append("RJH")
        elif name_key(a) in ppl:
            authors.append(f"[[{ppl[name_key(a)]}]]")
        else:
            authors.append(a)
            unmatched[a] = unmatched.get(a, 0) + 1
    cat = meta["categories"]
    d = {}
    fname = filename(title)
    if html.unescape(title) != fname:
        d["aliases"] = [html.unescape(title)]
    d["authors"] = authors
    d["type"] = KEEP[cat]
    details = strip_html(str(meta.get("details") or ""))
    em = re.search(r"<em>(.*?)</em>", str(meta.get("details") or ""))
    if em:
        d["outlet"] = strip_html(em.group(1))
    if details:
        d["details"] = details
    d["year"] = int(str(meta["date"])[:4])
    if meta.get("doi"):
        d["doi"] = f"https://doi.org/{meta['doi']}"
    if meta.get("arxiv"):
        d["arxiv"] = f"https://arxiv.org/abs/{meta['arxiv']}"
    if meta.get("file"):
        d["pdf"] = f"https://robjhyndman.com/papers/{meta['file']}"
    elif meta.get("link"):
        d["pdf"] = str(meta["link"])
    elif meta.get("figshare"):
        d["pdf"] = f"https://bridges.monash.edu/ndownloader/files/{meta['figshare']}"
    if meta.get("online"):
        d["online"] = str(meta["online"])
    if meta.get("jstor"):
        d["jstor"] = f"http://jstor.org/stable/{meta['jstor']}"
    if meta.get("github"):
        d["github"] = f"https://github.com/{meta['github']}"
    topics = meta.get("tags") or meta.get("tag") or []
    if isinstance(topics, str):
        topics = [topics]
    if topics:
        d["topics"] = [str(t) for t in topics]
    if p is not None:
        d["url"] = (f"https://robjhyndman.com/publications/{page}/" if p.stem == "index"
                    else f"https://robjhyndman.com/publications/{page}.html")
    d["status"] = STATUS[cat]
    d["bibkey"] = bibkey
    body = re.sub(r"\]\(/", "](https://robjhyndman.com/", body)
    body = re.sub(r'(src|href)="/', r'\1="https://robjhyndman.com/', body)
    body = re.sub(r"\{\{<\s*youtube\s+(\S+)\s*>\}\}", r"![](https://www.youtube.com/watch?v=\1)", body)
    return fname, d, (body + "\n" if body else "")


EXTRAS = ("url", "topics", "github", "online", "jstor")


def refresh(stem, d, abstract=""):
    """Updated text for an existing note this script created, or None."""
    path = VAULT / "Papers" / f"{stem}.md"
    old, _, body = fm.split(path.read_text())
    if not old:
        return None
    data = dict(old)
    if old.get("type") in (None, "draft"):
        # Hand-written note: only the authors and key, and the website link if it is missing.
        data["bibkey"], data["authors"] = d["bibkey"], d["authors"]
        if d.get("url") and not old.get("url"):
            data["url"] = d["url"]
        changed = [k for k in data if data[k] != old.get(k)]
        return (path, fm.emit(data, body), changed) if changed else None
    for k in REFRESH:
        if k not in d:
            continue
        # Keep a hand-chosen outlet (e.g. a journal's full name) unless the
        # paper has changed type, such as a working paper becoming an article.
        if k == "outlet" and old.get("outlet") and old.get("type") == d["type"]:
            continue
        data[k] = d[k]
    # Website extras: only filled in where the note has none.
    for k in EXTRAS:
        if d.get(k) and not old.get(k):
            data[k] = d[k]
    new_body = body
    if not body.strip() and abstract.strip():
        new_body = abstract
    # A working paper that has been published: mark it published too.
    if (old.get("type") == "working paper" and d["type"] != "working paper"
            and data.get("status") in ("submitted", "revising")):
        data["status"] = "published"
    changed = [k for k in data if str(data.get(k)) != str(old.get(k))]
    if new_body != body:
        changed.append("abstract")
    if not changed:
        return None
    return path, fm.emit(data, new_body), changed


def main(apply, verbose):
    bib = parse_bib(read_cv("rjhpubs.bib"))
    check_size("rjhpubs.bib", len(bib), len(list((VAULT / "Papers").glob("*.md"))))
    keyed, have = existing_notes(bib)
    ppl = people()
    unmatched = {}
    new, updates = [], []
    for bibkey, p, meta, body in entries(bib):
        title = str(meta["title"])
        key = norm(title)
        page = None if p is None else (p.parent.name if p.stem == "index" else p.stem)
        if page in SKIP:
            continue
        for k in ([slug(page)] if page else []) + ([slug(meta["github"])] if meta.get("github") else []):
            if k in have:
                key = k
        note = keyed.get(bibkey) or have.get(key)
        built = build(bibkey, p, meta, body, page, ppl, {} if note else unmatched)
        if note:
            r = refresh(note, built[1], built[2])
            if r:
                updates.append(r)
            elif verbose:
                print(f"SKIP (exists as '{note}'): {title}")
            continue
        close = difflib.get_close_matches(key, list(have), n=1, cutoff=0.8)
        if close:
            print(f"CHECK: '{title}' not added; it looks like '{have[close[0]]}'")
            continue
        new.append(built)

    names = [n for n, _, _ in new]
    for i, (n, d, b) in enumerate(new):
        if (names.count(n) > 1 or (VAULT / "Papers" / f"{n}.md").exists()) and d["type"] == "conference paper":
            new[i] = (f"{n} (conference)", d, b)
            d.setdefault("aliases", [n])
    for n, _, _ in new:
        print(f"NEW: {n}")
    for path, _, changed in updates:
        print(f"UPDATE: {path.stem} ({', '.join(changed)})")
    if unmatched and verbose:
        print("\nAuthors without a People note (count):")
        for a, c in sorted(unmatched.items(), key=lambda x: -x[1]):
            close = difflib.get_close_matches(name_key(a), list(ppl), n=1, cutoff=0.7)
            print(f"  {c:3d} {a}" + (f"   ~ {ppl[close[0]]}?" if close else ""))
    if apply:
        for fname, d, body in new:
            target = VAULT / "Papers" / f"{fname}.md"
            if target.exists():
                print(f"CHECK: {target.name} already exists; not overwritten")
                continue
            target.write_text(fm.emit(d, body))
        for path, text, _ in updates:
            path.write_text(text)
    print(f"Papers: {len(new)} new, {len(updates)} updated" + ("" if apply else " (dry run)"))


if __name__ == "__main__":
    main("--apply" in sys.argv, "-v" in sys.argv)
