#!/usr/bin/env python3
"""USER_GUIDE.md and live/USER_GUIDE.tidal must stay in lockstep, section for section
and example for example.

The two guides are read side by side: section N of the markdown is SECTION N of the
executable file, and example N.M under it is example N.M there. Three things are
checked, because each has drifted before:

  * the sections and their titles agree;
  * the examples and their titles agree;
  * every code block under an example in the markdown is a run of lines of the same
    example in the executable file, so the page never shows code the file does not hold.

`--videos` also lists the examples whose video slot is still empty.
"""
import re, sys, pathlib

ROOT = pathlib.Path(__file__).resolve().parents[2]
MD   = ROOT / "USER_GUIDE.md"
TIDAL= ROOT / "live/USER_GUIDE.tidal"

MD_SECTION    = re.compile(r'^## (\d+)\.\s+(.*)$', re.M)                    # "## 7. Voicing strategies"
TIDAL_SECTION = re.compile(r'^--\s*SECTION (\d+)\s*[—-]\s*(.*)$', re.M)     # "-- SECTION 7 — Voicing strategies"
MD_EXAMPLE    = re.compile(r'^### (\d+\.\d+)\s+(.*)$')                      # "### 7.1 Flow, grid and root"
TIDAL_EXAMPLE = re.compile(r'^ ?-- (\d+\.\d+)\s+(.*)$')                     # " -- 7.1 FLOW, GRID AND ROOT"
VIDEO         = re.compile(r'youtu\.be/([\w-]+)')                         # a slot's id is ID until a clip is in it

def md_sections(text):
    return [(int(m.group(1)), m.group(2).strip()) for m in MD_SECTION.finditer(text)]

def tidal_sections(text):
    return [(int(m.group(1)), m.group(2).strip()) for m in TIDAL_SECTION.finditer(text)]

def norm(s):
    s = s.lower()
    s = re.sub(r'[`*_]', '', s)                 # markdown emphasis / code ticks
    s = re.sub(r'\s*\(.*?\)\s*', ' ', s)        # parenthetical asides
    s = re.sub(r'[^a-z0-9 ]', ' ', s)
    return ' '.join(s.split())

def tidal_examples(text):
    """number -> (title, its lines), an example running to the next example or section."""
    out, cur = {}, None
    for line in text.splitlines():
        m = TIDAL_EXAMPLE.match(line)
        if m:
            cur = m.group(1); out[cur] = (m.group(2).strip(), [])
        elif TIDAL_SECTION.match(line):
            cur = None
        elif cur:
            out[cur][1].append(line.rstrip())
    return out

def md_examples(text):
    """number -> (title, its fenced code blocks, each a list of lines)."""
    out, cur, block = {}, None, None
    for line in text.splitlines():
        if block is not None:
            if line.startswith("```"):
                out[cur][1].append(block); block = None
            else:
                block.append(line.rstrip())
            continue
        m = MD_EXAMPLE.match(line)
        if m:
            cur = m.group(1); out[cur] = (m.group(2).strip(), [])
        elif line.startswith("## ") or line.startswith("# "):
            cur = None
        elif cur and line.startswith("```haskell"):
            block = []
    return out

def md_regions(text):
    """number -> the markdown of that example, heading to the next heading."""
    out, cur = {}, None
    for line in text.splitlines():
        m = MD_EXAMPLE.match(line)
        if m:
            cur = m.group(1); out[cur] = ""
        elif line.startswith("#"):
            cur = None
        elif cur:
            out[cur] += line + "\n"
    return out

def held(block, lines):
    """Is `block` a run of consecutive lines of `lines`?"""
    n = len(block)
    return n == 0 or any(lines[i:i + n] == block for i in range(len(lines) - n + 1))

def main():
    md_text, td_text = MD.read_text(), TIDAL.read_text()
    md, td = md_sections(md_text), tidal_sections(td_text)
    problems = []
    if len(md) != len(td):
        problems.append(f"section count differs: USER_GUIDE.md has {len(md)}, "
                        f"live/USER_GUIDE.tidal has {len(td)}")
    mdn, tdn = {n: t for n, t in md}, {n: t for n, t in td}
    for n in sorted(set(mdn) | set(tdn)):
        if n not in mdn:
            problems.append(f"section {n} ({tdn[n]!r}) is in the .tidal guide but not the .md")
        elif n not in tdn:
            problems.append(f"section {n} ({mdn[n]!r}) is in the .md but not the .tidal guide")
        elif norm(mdn[n]) != norm(tdn[n]):
            problems.append(f"section {n} titles diverge:\n"
                            f"      md    : {mdn[n]}\n"
                            f"      tidal : {tdn[n]}")

    mde, tde = md_examples(md_text), tidal_examples(td_text)
    key = lambda n: tuple(int(x) for x in n.split("."))
    for n in sorted(set(mde) | set(tde), key=key):
        if n not in mde:
            problems.append(f"example {n} ({tde[n][0]!r}) is in the .tidal guide but not the .md")
        elif n not in tde:
            problems.append(f"example {n} ({mde[n][0]!r}) is in the .md but not the .tidal guide")
        else:
            if norm(mde[n][0]) != norm(tde[n][0]):
                problems.append(f"example {n} titles diverge:\n"
                                f"      md    : {mde[n][0]}\n"
                                f"      tidal : {tde[n][0]}")
            for block in mde[n][1]:
                if not held(block, tde[n][1]):
                    first = next((l for l in block if l.strip()), "")
                    problems.append(f"example {n}: a code block in the .md is not in the .tidal guide "
                                    f"(it begins {first.strip()[:60]!r})")

    if "--videos" in sys.argv:
        done, waiting, none = [], [], []
        for n, region in md_regions(md_text).items():
            ids = VIDEO.findall(region)
            (none if not ids else waiting if ids[0] == "ID" else done).append(n)
        print(f"guide videos: {len(done)} of {len(done) + len(waiting)} recorded"
              + (f"; waiting: {' '.join(waiting)}" if waiting else "")
              + (f"; no slot: {' '.join(none)}" if none else ""))

    if problems:
        print(f"guide lockstep: {len(problems)} problem(s)")
        for p in problems: print(f"  - {p}")
        return 1
    print(f"guide lockstep: OK — {len(md)} sections and {len(mde)} examples aligned")
    return 0

if __name__ == "__main__":
    sys.exit(main())
