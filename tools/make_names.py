"""Writes names.Rmd, the index of names, from the headings of the chapters: python3 tools/make_names.py
Run it after adding, renaming or removing an entry (_build.sh does). Do not edit names.Rmd."""
import os, re

book = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
files = re.findall(r'"([\w-]+)\.Rmd"', open(f"{book}/_bookdown.yml").read())
chapters = [f for f in files if f not in ("names", "references")]
text = {n: open(f"{book}/{n}.Rmd").read() for n in chapters}
entries = {}
for n in chapters:
    fenced = False
    for line in text[n].split("\n"):
        if line.startswith("```"): fenced = not fenced
        m = None if fenced else re.match(r"#{2,4} (.*?) \{#([\w-]+)[^}]*\}\s*$", line)
        if not m: continue
        head, label = m.groups(); names = re.match(r"((?:`[^`]+`(?:, | and | or )?)+)(.*)$", head)
        if not names: continue
        about = names.group(2).lstrip(": ").strip()
        for name in re.findall(r"`([^`]+)`", names.group(1)):
            entries.setdefault(name, []).append((about, label))
def key(name): return (re.sub(r"[^a-z0-9]", "", name.lower()), name)
rows, letter = [], None
for name in sorted(entries, key=key):
    first = (key(name)[0] or "?")[0].upper()
    if first != letter:
        letter = first; rows += ["", f"### {letter if letter.isalnum() else 'Symbols'} {{-}}", "", "| Name | What it is | Section |", "|---|---|---|"]
    for about, label in entries[name]:
        rows.append(f"| `{name}` | {about.replace('|', chr(92) + '|')} | \\@ref({label}) |")
new = ("<!-- Written by tools/make_names.py: do not edit. -->\n\n" +
        "# Index of names {#names}\n\nEvery name in the language and every R function that has an entry of its own in the reference.\n"
                 + "\n".join(rows) + "\n")
open(f"{book}/names.Rmd", "w").write(new)
print(len(entries), "names in the index")
