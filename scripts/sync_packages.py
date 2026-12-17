"""Sync Packages/ in the Obsidian vault with Rpackages.bib.

Adds a note for each R package that lacks one, with title, authors (linked to People, Rob as RJH, as in sync_publications.py),
cran, github, url, status and hex (the first sticker image found online).
GitHub repos come from the bib url or github_r_repos.txt.

In existing notes, title and authors always follow the bib, and github and url do
when the bib has them. status and cran follow it unless status was set by hand
(e.g. archived). A package that has left CRAN becomes `archived` if CRAN says it
was removed, otherwise `GitHub only`. hex, other properties and the note text are
left alone.

  /usr/bin/python3 -I sync_packages.py [--apply]
Run by `make` (through sync_all.py). Dry run by default; --apply writes the notes.
"""
import pathlib
import re
import sys
import urllib.error
import urllib.request

sys.path.insert(0, str(pathlib.Path(__file__).parent))
from sync_publications import PEOPLE_ALIASES, VAULT, check_size, fm, name_key, norm, people, read_cv

OUT = VAULT / "Packages"


def bib_entries():
    text = read_cv("Rpackages.bib")
    for m in re.finditer(r"@Manual\{R([^,]+),\n(.*?)\n\}", text, re.S):
        f = {k: " ".join(v.split()) for k, v in re.findall(r"(\w+) = \{(.*?)\},?\n", m.group(2) + "\n", re.S)}
        yield m.group(1), f


def clean(s):
    return re.sub(r"[{}]", "", s).replace("~", " ").replace("\\&", "&").strip()


def image_ok(url):
    try:
        req = urllib.request.Request(url, method="HEAD", headers={"User-Agent": "Mozilla/5.0"})
        with urllib.request.urlopen(req, timeout=10) as r:
            return r.status == 200 and r.headers.get("Content-Type", "").startswith("image/")
    except Exception:
        return False


def find_hex(pkg, web, repo):
    cands = []
    for site in filter(None, [web, f"https://pkg.robjhyndman.com/{pkg}"]):
        site = site.rstrip("/")
        cands += [f"{site}/logo.png", f"{site}/logo.svg",
                  f"{site}/reference/figures/logo.png", f"{site}/reference/figures/{pkg}-hex.png"]
    if repo:
        raw = f"https://raw.githubusercontent.com/{repo}/HEAD"
        cands += [f"{raw}/man/figures/{n}" for n in ("logo.png", "logo.svg", f"{pkg}-hex.png", f"{pkg}.png")]
    cands.append(f"https://robjhyndman.com/software/stickers/{pkg}.png")
    return next((c for c in cands if image_ok(c)), None)


def build(pkg, f, ppl, repos):
    title = clean(re.sub(r"^\{\{?" + re.escape(pkg) + r"\}?\}?:\s*", "", f.get("title", "")))
    authors = []
    for a in clean(f.get("author", "")).split(" and "):
        a = PEOPLE_ALIASES.get(a.replace(".", ""), a)
        if norm(a) in ("rob j hyndman", "rob hyndman", "r j hyndman"):
            authors.append("RJH")
        elif name_key(a) in ppl:
            authors.append(f"[[{ppl[name_key(a)]}]]")
        else:
            authors.append(a)
    url = f.get("url", "")
    on_cran = "CRAN.package" in f.get("doi", "") or "cran.r-project.org" in url.lower()
    gh = re.match(r"https?://github\.com/([^/]+/[^/#?]+)", url)
    repo = gh.group(1) if gh else repos.get(pkg.lower())
    web = None if (gh or "cran.r-project.org" in url.lower() or not url) else url
    return {
        "title": title,
        "authors": authors,
        "cran": f"https://CRAN.R-project.org/package={pkg}" if on_cran else None,
        "github": f"https://github.com/{repo}" if repo else None,
        "url": web,
        "status": "CRAN" if on_cran else "GitHub only",
    }


def removed_from_cran(pkg):
    """Whether CRAN says the package was removed; None if CRAN can't be reached."""
    try:
        with urllib.request.urlopen(f"https://CRAN.R-project.org/package={pkg}", timeout=10) as r:
            return "was removed from the CRAN repository" in r.read().decode("utf-8", "replace")
    except urllib.error.HTTPError as e:
        return False if e.code == 404 else None
    except Exception:
        return None


def refresh(pkg, path, d):
    """(new text, changed properties) for an existing note, or None."""
    old, _, body = fm.split(path.read_text())
    if not old:
        return None
    data = dict(old)
    data["title"], data["authors"] = d["title"], d["authors"]
    for k in ("github", "url"):
        if d[k]:
            data[k] = d[k]
    status = old.get("status")
    if status in (None, "", "CRAN", "GitHub only") and status != d["status"]:
        removed = removed_from_cran(pkg) if status == "CRAN" else False
        if removed is None:
            print(f"CHECK: {pkg} is no longer on CRAN in the bib, but CRAN couldn't be reached to confirm")
        elif removed:
            data["status"] = "archived"
        else:
            data["status"], data["cran"] = d["status"], d["cran"]
    changed = [k for k in data if (data[k] or None) != (old.get(k) or None)]
    return (fm.emit(data, body), changed) if changed else None


def main(apply):
    have = {p.stem.lower(): p for p in OUT.glob("*.md")}
    bib = list(bib_entries())
    check_size("Rpackages.bib", len(bib), len(have))
    repos = {}
    for line in read_cv("github_r_repos.txt").splitlines():
        if "/" in line and not line.startswith("#"):
            repos[line.strip().split("/")[-1].lower()] = line.strip()
    ppl = people()
    new = updated = 0
    for pkg, f in bib:
        d = build(pkg, f, ppl, repos)
        if pkg.lower() in have:
            path = have[pkg.lower()]
            r = refresh(pkg, path, d)
            if r:
                updated += 1
                print(f"UPDATE: {path.stem} ({', '.join(r[1])})")
                if apply:
                    path.write_text(r[0])
            continue
        d["hex"] = find_hex(pkg, d["url"], d["github"] and d["github"].removeprefix("https://github.com/"))
        new += 1
        print(f"NEW: {pkg}  hex: {d['hex'] or '-'}")
        if apply:
            (OUT / f"{pkg}.md").write_text(fm.emit(d, ""))
    print(f"Packages: {new} new, {updated} updated" + ("" if apply else " (dry run)"))


if __name__ == "__main__":
    main("--apply" in sys.argv)
