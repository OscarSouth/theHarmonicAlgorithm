#!/usr/bin/env python3
"""Type-check every commented alternative of the guide and the examples.

The guide and the examples leave alternatives commented beside the line
in play, for the reader to switch in:

    s <- lead "C maj" >>= \\start -> seek "*"
      $ cue start
      $ entropy 0.4
      -- $ entropy 0.9
      $ gen

The other gates drop comments, so an alternative can stop compiling without
anything noticing. Here each one is switched in, one at a time: the file is
followed block by block, and after every block that holds alternatives comes a
copy of it per alternative, with that line uncommented and, where it stands
for a line in play (the same chain word, the same field, the same binding),
that line taken out. The result goes through the corpus gate's session, so
nothing is evaluated.

Exit codes are the corpus gate's.
"""
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import check_corpus  # noqa: E402

ROOT = check_corpus.ROOT
DEFAULT_TARGETS = [
    "live/USER_GUIDE.tidal",
    "live/examples/00-QUICK_START.tidal",
    "live/examples/01-ENTROPY_LEVELS.tidal",
    "live/examples/02-COMPOSER_BLENDING.tidal",
    "live/examples/03-FORM_AND_KINETICS.tidal",
    "live/examples/04-SCORE.tidal",
    "live/examples/05-ALGORITHMIC_ORCHESTRATION.tidal",
]

# A comment that is code: a chain step, a lambda arrow, a list entry, a
# tuple's opening entry, a binding, or one of the transport lines.
ALT = re.compile(r"^(\s*)-- (\$ |-> |,|\( |[a-z][\w']*( [\w' ]+)? (=|<-) "
                 r"|runSync|runWith|stopSync|metronome)(.*)$")
BINDING = re.compile(r"^([a-z][\w']*)( [\w' ]+)? (=|<-) ")
FIELD = re.compile(r"^,\s*([a-z][\w']*)\s*= ")


def role(code):
    """What a line is in its block, so an alternative can find the line it replaces."""
    c = code.strip()
    if c.startswith("$ "):
        word = c.split()[1]
        if word.startswith("gen"):
            return ("$", "gen")
        return ("$", "drift" if word in ("dissonant", "consonant") else word)
    if c.startswith("-> "):
        return ("->", "")
    if c.startswith("( "):
        return ("(", "")
    if c.startswith(","):
        field = FIELD.match(c)
        if field:
            return ("field", field[1])
        return (",", '["~"') if '["~"' in c else None
    bound = BINDING.match(c)
    return ("bind", bound[1]) if bound else None


def is_code(line):
    return bool(line.strip()) and not line.lstrip().startswith("--")


def switched(text):
    """The text with a copy of each block per alternative, and their number."""
    out, count = [], 0
    for block in text.split("\n\n"):
        out.append(block)
        lines = block.split("\n")
        if not any(is_code(l) for l in lines):
            continue
        for i, line in enumerate(lines):
            m = ALT.match(line)
            if not m:
                continue
            indent = m[1]
            code = indent + line[len(indent) + 3:]
            its = role(code)
            alone = (its and its[0] == "bind" and indent == ""
                     and not code.split("--")[0].rstrip().endswith(">>="))
            if alone:
                copy = [code]                    # a one-line definition of its own
            else:
                # The line in play sits above its alternatives in the guide
                # and below them in the examples: nearest above, else below.
                replaced = None
                if its:
                    for q in [*range(i - 1, -1, -1), *range(i + 1, len(lines))]:
                        other = lines[q]
                        if not is_code(other):
                            continue
                        same_depth = len(other) - len(other.lstrip()) == len(indent)
                        if role(other) == its and (its[0] != "bind" or same_depth):
                            replaced = q
                            break
                copy = [x for q, x in enumerate(lines) if q != replaced]
                copy[copy.index(line)] = code
            count += 1
            out.append(f" -- ALTERNATIVE {count}: {line.strip()[:90]}\n" + "\n".join(copy))
    return "\n\n".join(out), count


def main():
    targets = sys.argv[1:] or DEFAULT_TARGETS
    missing = [t for t in targets if not (ROOT / t).exists()]
    if missing:
        print(f"alternatives typecheck: missing {', '.join(missing)}", file=sys.stderr)
        return 2
    sources, total = [], 0
    for t in targets:
        text, n = switched((ROOT / t).read_text())
        sources.append((t, text))
        total += n
    return check_corpus.check(
        sources, label="alternatives typecheck",
        unit=f"files with {total} alternatives switched in")


if __name__ == "__main__":
    sys.exit(main())
