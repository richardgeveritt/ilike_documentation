"""Checks of the book, without running R: python3 tools/check_book.py
Labels (missing, repeated), fences, citations, design codes, long paragraphs, and names in the language or the
package that no chapter mentions."""
import re, glob, os
here = book = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
root = os.path.join(os.path.dirname(book), "ilike")      # the package
order = "index tutorials choosing file statements distributions factors integrated state-space algorithms moves adaptation smc-settings optimisers functions results tuning converters verified appendix".split()
text = {n: open(f"{here}/{n}.Rmd").read() for n in order if os.path.exists(f"{here}/{n}.Rmd")}
print("missing files:", [n for n in order if n not in text])
labels = {}
for n, s in text.items():
    for l in re.findall(r"^#+ .*\{#([\w-]+)[^}]*\}", s, re.M) + ["eq:" + e for e in re.findall(r"\(\\?#eq:([\w-]+)\)", s)]: labels.setdefault(l, []).append(n)
print("repeated labels:", {l: f for l, f in labels.items() if len(f) > 1})
bib = open(f"{book}/ilike_documentation.bib").read(); keys = set(re.findall(r"@\w+\{([^,\s]+),", bib))
for n, s in text.items():
    bad = sorted({r for r in re.findall(r"\\@ref\(((?:eq:)?[\w-]+)\)", s) if r not in labels})
    prose = re.sub(r"```.*?```", "", s, flags=re.S); clean = re.sub(r"`[^`]*`", "", prose)
    cites = sorted({c for c in re.findall(r"(?<![\w\\.])@([A-Za-z][\w:-]*\d{4}\w*)", clean) if c not in keys})
    codes = re.findall(r"\bC\d{2,4}\b|(?<!stan-)\bdev/|\bPS-\d|\bTW-S|\b0\.0\.\d+", s)
    long = [len(p.split()) for p in prose.split("\n\n") if len(p.split()) > 140 and not p.lstrip().startswith(("|", "<!--"))]
    print(f"{n:14s} words {len(s.split()):6d} entries {len(re.findall('^### ', s, re.M)):3d} fences {'ok' if s.count('```') % 2 == 0 else 'ODD'}"
          f" | dead links {bad} | no citation {cites} | codes {sorted(set(codes))} | long {long} | em-dash {clean.count('—')}")
old = {l[:-5] for l in open(f"{book}/old_pages.txt").read().split()} if os.path.exists(f"{book}/old_pages.txt") else set()
print("pages of the old book whose label has gone (see _redirects.R):", sorted(old - set(labels)))
everything = "\n".join(text.values())
said = lambda w: re.search(r"(?<![\w.])" + re.escape(w) + r"(?!\w)", everything)
src = open(f"{root}/src/builtins.cpp").read(); blocks = re.split(r'b\.name = "', src)[1:]
print("built-ins never mentioned:", sorted({b.split('"')[0] for b in blocks if not said(b.split('"')[0])}))
exports = re.findall(r"^export\(([\w.]+)\)", open(f"{root}/NAMESPACE").read(), re.M)
print("exports never mentioned:", [e for e in exports if not said(e)])
gone = {}
for b in blocks:
    for a in re.findall(r'(?:required|optional)\("(\w+)"', b):
        if not said(a): gone.setdefault(a, set()).add(b.split('"')[0])
print("arguments never mentioned:", gone)
