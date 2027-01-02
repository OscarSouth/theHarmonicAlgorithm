#!/usr/bin/env python3
"""The snippet prefix index in USER_GUIDE.md must match live/system/pulsar/snippets.cson.

Snippets are the primary live-performance interface, and the guide's prefix index
is how a reader discovers them. A snippet added or renamed without updating the
table leaves the guide quietly lying.

A body is also checked for `$` followed by a letter. Pulsar reads that as a
variable and an unknown one expands to nothing, so `$d 0.9` arrives as ` 0.9`
and still type-checks. Tab stops are `$1` and `${1:default}`; Haskell's
application is written `$ d`.
"""
import re, sys, pathlib

ROOT  = pathlib.Path(__file__).resolve().parents[2]
CSON  = ROOT / "live/system/pulsar/snippets.cson"
MD    = ROOT / "USER_GUIDE.md"

def cson_prefixes(text):
    return sorted({m.group(1) for m in re.finditer(r"^\s*'prefix':\s*'([^']+)'", text, re.M)})

def md_prefixes(text):
    """Prefixes listed in the 'prefix index' table only — not prose mentions."""
    m = re.search(r'\*\*The prefix index:\*\*(.*?)(?:\n\n(?!\|))', text, re.S)
    if not m:
        return None
    table = m.group(1)
    found = set()
    for line in table.splitlines():
        if not line.strip().startswith('|'):
            continue
        cells = line.split('|')
        if len(cells) < 3:
            continue
        # column 2 holds the prefixes; skip the header/separator rows
        found |= set(re.findall(r'`([a-z0-9\',]+)`', cells[2]))
    return sorted(found)

def swallowed(text):
    """(line number, text) of every body line holding a `$name` Pulsar would delete."""
    return [(n, line.strip()) for n, line in enumerate(text.splitlines(), 1)
            if not line.lstrip().startswith("#") and re.search(r"\$[A-Za-z_]", line)]

def main():
    lost = swallowed(CSON.read_text())
    if lost:
        print(f"snippet bodies: {len(lost)} line(s) with a `$name` Pulsar expands to nothing")
        for n, line in lost: print(f"  - snippets.cson:{n}: {line}")
        return 1

    cson = cson_prefixes(CSON.read_text())
    md   = md_prefixes(MD.read_text())

    if md is None:
        print("snippet index: FAILED to locate '**The prefix index:**' table in USER_GUIDE.md")
        return 1

    missing = sorted(set(cson) - set(md))   # in the library, undocumented
    extra   = sorted(set(md) - set(cson))   # documented, but no such snippet

    if missing or extra:
        print(f"snippet index: mismatch ({len(cson)} in snippets.cson, {len(md)} in the guide table)")
        for p in missing: print(f"  - {p!r} exists in snippets.cson but is missing from the guide table")
        for p in extra:   print(f"  - {p!r} is listed in the guide table but has no snippet")
        return 1

    print(f"snippet index: OK — {len(cson)} prefixes reconciled")
    return 0

if __name__ == "__main__":
    sys.exit(main())
