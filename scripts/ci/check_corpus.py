#!/usr/bin/env python3
"""Type-check real performance files against the library.

The guide gate covers `live/USER_GUIDE.tidal`. It is not enough on its own:
the guide is written to the API as documented, while the arrangement files are
written to the API as it actually behaves, and the two drifted apart unnoticed
(`oct` was declared `Int -> Pattern ValueMap` in the library while every
performance file called it with a mini-notation pattern).

Blocks are never evaluated. Every block is entered as a declaration group that
opens on a column-0 `name =`, which GHCi reads as declarations and never as a
statement: an expression block is bound to a throwaway name, a declaration
block goes in behind one, and a bind becomes a lazy binding. So whatever a block
says, GHCi type-checks it and runs nothing. Nothing here reaches an audio
target, and nothing needs Neo4j.

The files are fed twice in one session. A performance file is one voice in a
session of several and may use a name a later file binds, so the first pass
only binds; the second, with every name in place, is the one that is judged.
A name still missing then is a renamed or removed library function.

Exit 0 = clean, 1 = errors (each named by file and block), 2 = the harness or
the boot file failed.
"""
import re
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BOOT = "live/BootTidal.hs"
DONE = "__CORPUS_CHECK_COMPLETE__"
# The boot file's last line. `:script` stops at the first error, so its
# absence means the boot did not finish.
BOOTED = "boot complete."
MARK = "@@BLOCK"
JUDGED = "@@JUDGED"
# Files under here are the performer's own and git-ignored: absent in CI.
PRIVATE = "live/local/"

# The files that exercise the live surface hardest: a full performance state,
# a launcher with every instrument family, a walking-bass score, drum parts,
# and the README video examples. Add to this list rather than widening it to a
# glob — the point is a fast gate on representative code, not a whole-corpus
# sweep.
# Order matters: files are fed to one session the way a performer evaluates
# them, drum pattern before the arrangement that plays it, arrangement before
# launcher.
DEFAULT_TARGETS = [
    "live/drumpats/afro-cuban/bolero.tidal",
    "live/drumpats/dub/rockers.tidal",
    # With the two above, these use every name the other drum patterns use.
    "live/drumpats/afro-cuban/guaracha.tidal",
    "live/drumpats/afro-cuban/salsa.tidal",
    "live/drumpats/afro-cuban/rumba.tidal",
    "live/drumpats/latin/bossa-nova.tidal",
    "live/drumpats/electro/freestyle.tidal",
    "live/local/archive/misc/2026-05-01_office.tidal",
    "live/local/perform/state.tidal",
    "live/local/archive/concert/06-rosslynCastle.tidal",
    "live/docs/JAZZ_DIAGNOSTIC.tidal",
    "live/docs/ORCHESTRAL_CATALOGUE.tidal",
    "live/docs/NANOSYNTH_CATALOGUE.tidal",
    "live/examples/00-QUICK_START.tidal",
    "live/examples/01-ENTROPY_LEVELS.tidal",
    "live/examples/02-COMPOSER_BLENDING.tidal",
    "live/examples/03-FORM_AND_KINETICS.tidal",
    "live/examples/04-SCORE.tidal",
    "live/examples/05-ALGORITHMIC_ORCHESTRATION.tidal",
]

# What a declaration binds: a name, or a list or tuple of names
# (`[wind, strg] = …`, `(kickseq, hhseq) = …`).
NAMES = r"(\[[\w', ]+\]|\([\w', ]+\)|[a-z_][\w']*)"
# A binding at column 0 followed by `=` is a declaration group; anything else
# that is not a bind or a GHCi command is an expression we can name and drop.
# The `=` must stand alone, nothing before it may apply or combine, and it may
# not sit in a trailing comment, so a pattern line that merely contains one
# (`d1 $ note "0" |= vel 1`, `x >= y`, `print s  -- a = b`) stays an
# expression, as does a `let … in …`.
DECL = re.compile(r"^(?!let(?![\w']))" + NAMES
                  + r"(?:(?!--)[^=\n$#])*(?<![<>/=!|~+*&.:-])=(?![=<>])", re.M)
# GHCi's own `let x = …` is a declaration group set in by the `let`; a line
# left of the bindings makes it a `let … in …` expression instead.
LET = re.compile(r"let(?![\w'])")
# `s <- seek "*" $ gen` becomes a lazy binding, so the name carries its real
# type into later blocks without the generation ever running.
BIND = re.compile(r"^([a-z_][\w']*)\s*<-\s*(.*)$")
ERR = re.compile(r"^(?:<interactive>:[\d(),:-]+:\s*error:|\*\*\* Exception:)\s*(.*)$")
BOOT_ERR = re.compile(r"^(?:\S*/)?BootTidal\.hs:[\d(),:-]+:\s*error:\s*(.*)$")


def blocks(text):
    """Split on blank lines, the way the editor does."""
    for raw in text.split("\n\n"):
        block = "\n".join(
            ln for ln in raw.splitlines() if not ln.lstrip().startswith("--")
        ).strip("\n")
        if block.strip():
            yield block


def payload(sources):
    """GHCi lines for (label, text) sources, and each block's (label, head)."""
    lines, origins = [], []

    def enter(label, head, body):
        # Errors go to stderr, so a marker written there ahead of each
        # block says which block an error belongs to.
        lines.append(f'CorpusIO.hPutStrLn CorpusIO.stderr "{MARK} {len(origins)}"')
        lines.extend(body)
        origins.append((label, head.strip()[:70]))

    for label, text in sources:
        for block in blocks(text):
            rows = block.splitlines()
            # GHCi commands are skipped. A `:}` anywhere would also end the
            # `:{` the block is wrapped in and let the rest run as typed.
            if rows[0].lstrip().startswith(":") or any(
                    ln.strip() == ":}" for ln in rows):
                continue
            # A file may pull in a module of its own; imports are entered as
            # imports, never wrapped, and whatever follows them in the block
            # is a block of its own.
            imports = []
            while rows and rows[0].startswith("import "):
                imports.append(rows.pop(0))
            if imports:
                enter(label, imports[0], imports)
            if not rows:
                continue
            if LET.match(rows[0]):
                bound = ["   " + rows[0][3:]] + rows[1:]
                bound = bound[1:] if not bound[0].strip() else bound
                col = len(bound[0]) - len(bound[0].lstrip()) if bound else 0
                if bound and all(not ln[:col].strip() for ln in bound):
                    rows = [ln[col:] for ln in bound]
            head, *rest = rows
            bind = BIND.match(head)
            # Each body opens on a column-0 `name =`, which no GHCi statement
            # can, so GHCi declares it and runs none of it.
            if bind:
                name, first = bind.group(1), bind.group(2)
                body = f"{name} = unsafePerformIO (\n" + "\n".join(
                    ["      " + first] + ["      " + ln for ln in rest]
                ) + "\n      )"
            elif DECL.search("\n".join(rows)):
                body = "_chk = ()\n" + "\n".join(rows)
            else:
                body = "_chk =\n" + "\n".join("      " + ln for ln in rows)
            enter(label, head, [":{", body, ":}"])
    return lines, origins


def run_session(lines):
    """Boot Tidal as Pulsar does, feed the payload, return (stdout, stderr)."""
    # Same reset as the guide gate: `:script` then `:m` plus the boot file's
    # own imports, so the session sees exactly the surface Pulsar sees.
    boot_imports = "\n".join(
        ln.rstrip() for ln in (ROOT / BOOT).read_text().splitlines()
        if ln.startswith("import ")
    )
    with tempfile.TemporaryDirectory() as tmp:
        session = Path(tmp) / "session.ghci"
        session.write_text(
            f":script {BOOT}\n:m\n{boot_imports}\n"
            "import System.IO.Unsafe (unsafePerformIO)\n"
            "import qualified System.IO as CorpusIO\n"
            + "\n".join(lines)
            + f'\nCorpusIO.hPutStrLn CorpusIO.stderr "{JUDGED}"\n'
            + "\n".join(lines)
            + f'\nputStrLn "{DONE}"\n:quit\n'
        )
        proc = subprocess.run(
            ["stack", "ghci",
             "--ghci-options=-v0 -Wno-unused-matches -Wno-unused-local-binds "
             "-Wno-unused-do-bind -Wno-name-shadowing -Wno-missing-signatures"],
            cwd=ROOT, stdin=session.open(), capture_output=True, text=True)
    return proc.stdout, proc.stderr


def boot_failure(stdout, stderr):
    """None when the boot finished, else the report to print."""
    if DONE in stdout and BOOTED in stdout:
        return None
    errs = stderr.splitlines()
    first = next((i for i, l in enumerate(errs) if BOOT_ERR.match(l)), None)
    if first is not None:
        shown = [l for l in errs[first:first + 8] if not l.startswith(MARK)]
        return f"{BOOT} did not load:\n  " + "\n  ".join(shown)
    return ("harness did not complete — GHCi failed to start or the boot "
            "file errored.\n" + (stdout + stderr)[-3000:])


def errors(stderr):
    """The judged pass's errors, each once, as (block index, head, detail)."""
    found, seen, block = [], set(), None
    lines = stderr.splitlines()
    lines = lines[lines.index(JUDGED) + 1:] if JUDGED in lines else lines
    for i, line in enumerate(lines):
        if line.startswith(MARK):
            block = int(line.split()[1])
            continue
        m = ERR.match(line)
        if not m:
            continue
        detail = []
        for nxt in lines[i + 1:i + 9]:
            if ERR.match(nxt) or nxt.startswith(MARK):
                break
            if nxt.strip():
                detail.append(nxt.rstrip())
        key = (block, m.group(1), tuple(detail[:2]))
        if key not in seen:
            seen.add(key)
            found.append((block, m.group(1), detail))
    return found


def check(sources, label="corpus typecheck", unit="performance files"):
    """Type-check (label, text) sources in one session. Returns the exit code."""
    lines, origins = payload(sources)
    stdout, stderr = run_session(lines)
    failed = boot_failure(stdout, stderr)
    if failed:
        print(f"{label}: {failed}", file=sys.stderr)
        return 2

    problems = errors(stderr)
    if problems:
        print(f"{label}: {len(problems)} error(s)", file=sys.stderr)
        for block, head, detail in problems:
            where, first = origins[block] if block is not None else ("(session)", "")
            print(f"\n  {where}  | {first}", file=sys.stderr)
            print(f"    {head}", file=sys.stderr)
            for d in detail:
                print(f"    {d.strip()}", file=sys.stderr)
        return 1

    print(f"{label}: OK — {len(origins)} blocks across "
          f"{len(sources)} {unit} type-check against the library")
    return 0


def main():
    targets = sys.argv[1:] or DEFAULT_TARGETS
    missing = [t for t in targets if not (ROOT / t).exists()]
    # A tracked file that is gone has been renamed or never committed; only
    # the performer's own files may be absent, and only from the default list.
    fatal = [t for t in missing if sys.argv[1:] or not t.startswith(PRIVATE)]
    if fatal:
        print(f"corpus typecheck: missing {', '.join(fatal)}", file=sys.stderr)
        return 2
    targets = [t for t in targets if t not in missing]
    if missing:
        print(f"corpus typecheck: skipping {len(missing)} file(s) not present "
              f"({', '.join(missing)})")
    return check([(t, (ROOT / t).read_text()) for t in targets])


if __name__ == "__main__":
    sys.exit(main())
