"""Give each People note a Papers / Packages section only when it has one.

A person gets "## Papers" if a note in Papers/ links to them, and "## Packages"
if a note in Packages/ does. The sections are kept at the end of the note.
Rerun after adding papers, packages or people. Dry run unless --apply.
"""
import os
import pathlib
import re
import sys

V = pathlib.Path(os.environ.get("VAULT_DIR", pathlib.Path.home() / "Obsidian"))
SECTIONS = {
    "Papers": (
        "## Papers\n\n```base\nfilters:\n  and:\n    - file.inFolder(\"Papers\")\n"
        "    - file.hasLink(this.file)\nviews:\n  - type: table\n    name: Papers\n"
        "    order:\n      - file.name\n      - authors\n      - year\n      - type\n"
        "      - outlet\n      - url\n    sort:\n      - property: year\n        direction: ASC\n"
        "      - property: file.name\n        direction: ASC\n    columnSize:\n"
        "      note.year: 82\n      note.type: 117\n```\n"
    ),
    "Packages": (
        "## Packages\n\n```base\nfilters:\n  and:\n    - file.inFolder(\"Packages\")\n"
        "    - file.hasLink(this.file)\nviews:\n  - type: table\n    name: Packages\n"
        "    order:\n      - file.name\n      - title\n      - authors\n      - status\n"
        "      - cran\n      - github\n      - url\n    sort:\n      - property: file.name\n"
        "        direction: ASC\n```\n"
    ),
}
# Earlier forms of a section, removed when found.
OLD = ["## Papers\n\n![[Papers.base#Coauthored papers]]\n", "## Packages\n\n![[Packages.base#Coauthored packages]]\n"]
LINK = re.compile(r"\[\[([^\]|#]+)")


def linked(folder):
    out = set()
    for p in (V / folder).glob("*.md"):
        out |= {m.strip() for m in LINK.findall(p.read_text())}
    return out


def main():
    apply = "--apply" in sys.argv
    targets = {k: linked(k) for k in SECTIONS}
    changed = 0
    for p in sorted((V / "People").glob("*.md")):
        text = p.read_text()
        body = text
        for s in list(SECTIONS.values()) + OLD:
            body = body.replace("\n" + s, "").replace(s, "")
        body = body.rstrip("\n") + "\n"
        for k, s in SECTIONS.items():
            if p.stem in targets[k]:
                body += "\n" + s
        if body != text:
            changed += 1
            print(p.name)
            if apply:
                p.write_text(body)
    print(f"{changed} notes {'changed' if apply else 'would change'}")


main()
