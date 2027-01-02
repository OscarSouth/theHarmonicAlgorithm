#!/bin/sh
# theHarmonicAlgorithm -- macOS setup.
#
# Idempotent: safe to re-run, converges to the same state, and reports what was
# already correct rather than redoing it. Nothing here touches git, and nothing
# here edits your shell files.
#
# It does NOT install system packages. Dependencies are checked and reported
# with the command to install them. The one exception is GHC, which is fetched
# through ghcup (ghcup itself is a prerequisite).
#
# The steps marked SILENT below fail without any error if omitted: SuperCollider
# starts, Tidal answers, `d1 $ s "bd"` works, and none of this project's
# definitions exist.
#
#   ./scripts/install-macos.sh                 full setup
#   ./scripts/install-macos.sh --check         report only, change nothing
#   ./scripts/install-macos.sh --no-build      skip stack build/test
#   ./scripts/install-macos.sh --with-graph    also set up Neo4j + the corpus
#
# The Linux counterpart is scripts/install-linux.sh; the two keep the same step
# numbers so they can be read side by side. The repo files they configure are
# cross-platform; only the wiring differs.
set -eu

REPO=$(cd "$(dirname "$0")/.." && pwd)
GHC_WANT=9.10.3
PLUGIN_MIN=4.1.3
HYDRA_MIN=0.4.3
CORPUS_TAG=corpus-v3
SC_APP=/Applications/SuperCollider.app
PULSAR_APP=/Applications/Pulsar.app
SC_SUPPORT="$HOME/Library/Application Support/SuperCollider"

CHECK=0; BUILD=1; GRAPH=0
for a in "$@"; do
  case "$a" in
    --check)      CHECK=1 ;;
    --no-build)   BUILD=0 ;;
    --with-graph) GRAPH=1 ;;
    -h|--help)    sed -n '2,23p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *) echo "unknown option: $a (try --help)" >&2; exit 2 ;;
  esac
done

# ---------------------------------------------------------------- output ----
BOLD=''; DIM=''; OFF=''
[ -t 1 ] && { BOLD=$(printf '\033[1m'); DIM=$(printf '\033[2m'); OFF=$(printf '\033[0m'); }
# The current step, so an abort can name where it stopped: under `set -e` a
# failing command exits without output, leaving later steps silently unrun.
STEP="startup"
FINISHED=0
step() { STEP="$*"; printf '\n%s==> %s%s\n' "$BOLD" "$*" "$OFF"; }
on_exit() {
  [ "$FINISHED" -eq 1 ] && return 0
  printf '\n%s!! Aborted during: %s%s\n' "$BOLD" "$STEP" "$OFF" >&2
  printf '   Steps after this one did NOT run. Fix the cause and re-run --\n' >&2
  printf '   this script is idempotent, so completed steps are skipped.\n' >&2
}
trap on_exit EXIT
ok()   { printf '  %s\n' "$*"; }
note() { printf '  %s%s%s\n' "$DIM" "$*" "$OFF"; }
warn() { printf '  !! %s\n' "$*"; }
die()  { printf '\nAborted: %s\n' "$*" >&2; exit 1; }
would() { [ "$CHECK" -eq 1 ] && { ok "would: $*"; return 0; } || return 1; }

MISSING=0
need() {  # need <cmd> <install hint> [optional]
  # ${3:-} not $3 -- `set -u` aborts on an unbound positional, and most calls
  # pass only two arguments.
  if command -v "$1" >/dev/null 2>&1; then
    ok "$1"
  elif [ "${3:-}" = optional ]; then
    note "$1 not found (optional) -- $2"
  else
    warn "$1 NOT FOUND -- $2"; MISSING=$((MISSING + 1))
  fi
}
# An application's command-line tool: on PATH, or inside the .app bundle. The
# cask installs the bundle; the PATH entry is a separate, optional step.
tool() {  # tool <cmd> <path inside bundle>  -> prints the resolved command
  command -v "$1" 2>/dev/null || { [ -x "$2" ] && printf '%s\n' "$2"; } || true
}
# macOS ships no timeout(1).
with_timeout() { perl -e 'alarm shift; exec @ARGV' "$@"; }

# --------------------------------------------------------------- guards -----
[ "$(uname -s)" = Darwin ] || die "this script is macOS-only; on Linux run scripts/install-linux.sh."
cd "$REPO"
[ -f stack.yaml ] && [ -d live ] || die "not a theHarmonicAlgorithm checkout: $REPO"

printf '%stheHarmonicAlgorithm -- macOS setup%s\n' "$BOLD" "$OFF"
note "repo: $REPO"
note "macOS $(sw_vers -productVersion), $(uname -m)"
[ "$CHECK" -eq 1 ] && note "--check: reporting only, nothing will be written"

# -------------------------------------------------------- 0. location ------
step "0. ~/.stack/global-project"
# The checkout is addressed by this path in the agent guidance and in older
# notes. A symlink keeps one address on every machine wherever the clone lives.
GP="$HOME/.stack/global-project"
if [ "$(cd "$GP" 2>/dev/null && pwd -P)" = "$(pwd -P)" ]; then
  ok "resolves to this checkout"
elif [ ! -e "$GP" ] && [ ! -L "$GP" ]; then
  if would "symlink $GP -> $REPO"; then :
  else mkdir -p "$HOME/.stack"; ln -s "$REPO" "$GP"; ok "symlinked"; fi
else
  warn "$GP exists and is something else -- left alone."
  note "stack creates a stub there on first use. If it holds only stack.yaml and"
  note "README.txt:  mv \"$GP\" \"$GP.bak\" && ln -s \"$REPO\" \"$GP\""
fi

# ------------------------------------------------------------ 1. deps -------
step "1. dependencies"
xcode-select -p >/dev/null 2>&1 && ok "Xcode command line tools" || {
  warn "Xcode command line tools NOT FOUND -- xcode-select --install"; MISSING=$((MISSING + 1)); }
need brew     "https://brew.sh/" optional
need git      "xcode-select --install"
need ghcup    "curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh"
need stack    "ghcup install stack"
need python3  "xcode-select --install   (or: brew install python)"
need curl     "ships with macOS"
SCLANG=$(tool sclang "$SC_APP/Contents/MacOS/sclang")
if [ -n "$SCLANG" ]; then ok "sclang ($SCLANG)"
else warn "SuperCollider NOT FOUND -- brew install --cask supercollider"; MISSING=$((MISSING + 1)); fi
PULSAR=$(tool pulsar "$PULSAR_APP/Contents/Resources/pulsar.sh")
if [ -n "$PULSAR" ]; then ok "pulsar ($PULSAR)"
else warn "Pulsar NOT FOUND -- brew install --cask pulsar"; MISSING=$((MISSING + 1)); fi
[ "$GRAPH" -eq 1 ] && need docker "brew install --cask docker  (then start Docker Desktop once)"
if python3 -c 'import flask' 2>/dev/null; then ok "python3 flask"
else warn "python3 flask NOT FOUND -- python3 -m pip install --user --break-system-packages flask   (scripts/tidal-monitor)"
     note "Homebrew's python3 refuses plain pip installs (PEP 668); --user keeps this out of Homebrew's tree."
     MISSING=$((MISSING + 1)); fi
for q in SuperDirt Dirt-Samples; do
  if [ -d "$SC_SUPPORT/downloaded-quarks/$q" ]; then ok "quark $q"
  else warn "SuperCollider quark $q missing -- in SuperCollider: Quarks.install(\"$q\")  then recompile"; MISSING=$((MISSING + 1)); fi
done
[ "$MISSING" -eq 0 ] || die "$MISSING dependency/ies missing (see above). Install them and re-run."

# ------------------------------------------------------------- 2. GHC ------
step "2. GHC $GHC_WANT"
. "$HOME/.ghcup/env" 2>/dev/null || true
export GHCUP_SKIP_UPDATE_CHECK=1
HAVE=$(ghc --version 2>/dev/null | sed 's/.*version //' || echo none)
if [ "$HAVE" = "$GHC_WANT" ]; then
  ok "already $GHC_WANT"
elif would "ghcup install ghc $GHC_WANT && ghcup set ghc $GHC_WANT (have: $HAVE)"; then :
else
  ok "have $HAVE, installing $GHC_WANT"
  ghcup install ghc "$GHC_WANT" && ghcup set ghc "$GHC_WANT"
fi

# ------------------------------------------------- 3. CLAUDE.md  (SILENT) ---
step "3. agent guidance stub"
# .github/CLAUDE.md is loaded by import from a root CLAUDE.md, which is
# gitignored; without this stub a clone carries no agent guidance.
if [ -f CLAUDE.md ]; then
  ok "CLAUDE.md present"
elif would "create CLAUDE.md -> @.github/CLAUDE.md"; then :
else
  echo '@.github/CLAUDE.md' > CLAUDE.md; ok "created CLAUDE.md"
fi

# ----------------------------------------------------------- 4. build ------
step "4. build"
if [ "$BUILD" -eq 0 ]; then note "skipped (--no-build)"
elif would "stack build && stack test"; then :
else
  stack build
  ok "built"
  stack test 2>&1 | grep -E "examples, .* failures|Test suite" | sed 's/^/  /' || true
fi

# --------------------------------------------- 5. SafeMIDIOut  (SILENT) ----
step "5. SafeMIDIOut.sc"
# Without this class the startup file aborts before writing sc_ready and the
# launcher waits indefinitely with no error. Symlinked, never copied: a copy
# diverges from the repository silently.
# sclang is asked rather than assumed, but under a timeout: it compiles the
# whole class library on startup, and one unreadable file in the extensions
# directory -- a symlink into a moved repo, say -- aborts the compile before
# `0.exit` is reached, so sclang never returns. That is the same directory this
# step repairs, so without the timeout a broken link blocks its own fix.
EXT=$(
  D=$(mktemp -d); T="$D/extdir.scd"
  printf 'Platform.userExtensionDir.postln; 0.exit;\n' > "$T"
  with_timeout 30 "$SCLANG" "$T" 2>/dev/null | grep '^/' | tail -1 || true
  rm -rf "$D"
)
if [ -n "$EXT" ]; then :; else
  EXT="$SC_SUPPORT/Extensions"
  note "sclang did not answer -- using the platform default"
fi
note "userExtensionDir: $EXT"
if [ "$(readlink "$EXT/SafeMIDIOut.sc" 2>/dev/null || true)" = "$REPO/live/system/SafeMIDIOut.sc" ]; then
  ok "already symlinked"
elif would "symlink $EXT/SafeMIDIOut.sc -> live/system/SafeMIDIOut.sc"; then
  [ -e "$EXT/SafeMIDIOut.sc" ] && [ ! -L "$EXT/SafeMIDIOut.sc" ] && {
    cmp -s "$EXT/SafeMIDIOut.sc" "$REPO/live/system/SafeMIDIOut.sc" \
      && note "a copy is installed, identical to the repository's today" \
      || warn "a copy is installed and DIFFERS from the repository's"; }
else
  mkdir -p "$EXT"
  [ -e "$EXT/SafeMIDIOut.sc" ] && [ ! -L "$EXT/SafeMIDIOut.sc" ] && \
    mv "$EXT/SafeMIDIOut.sc" "$EXT/SafeMIDIOut.sc.bak" && note "existing copy -> SafeMIDIOut.sc.bak"
  ln -sfn "$REPO/live/system/SafeMIDIOut.sc" "$EXT/SafeMIDIOut.sc"; ok "symlinked"
fi

# ------------------------------------------------ 6. snippets  (SILENT) ----
step "6. snippets"
# A copy diverges and a snippet prefix stops expanding, with nothing in the
# editor to indicate why.
SNIP="$HOME/.pulsar/snippets.cson"
if [ "$(readlink "$SNIP" 2>/dev/null || true)" = "$REPO/live/system/pulsar/snippets.cson" ]; then
  ok "already symlinked"
elif would "symlink $SNIP -> live/system/pulsar/snippets.cson"; then :
else
  mkdir -p "$HOME/.pulsar"
  [ -e "$SNIP" ] && [ ! -L "$SNIP" ] && mv "$SNIP" "$SNIP.bak" && note "existing copy -> snippets.cson.bak"
  ln -sfn "$REPO/live/system/pulsar/snippets.cson" "$SNIP"; ok "symlinked"
fi

# ------------------------------------------------------- 7. Pulsar pkg -----
step "7. tidalcycles package (>= $PLUGIN_MIN)"
if pgrep -x Pulsar >/dev/null 2>&1; then
  if [ "$CHECK" -eq 1 ]; then note "Pulsar is running -- a real run needs it closed"
  else die "Pulsar is running. Quit it first -- it rewrites config.cson on exit and
     the package directory cannot be replaced underneath it."; fi
fi
PKG="$HOME/.pulsar/packages/tidalcycles"
PV=$(sed -n 's/.*"version": *"\([^"]*\)".*/\1/p' "$PKG/package.json" 2>/dev/null | head -1 || true)
if [ -z "$PV" ]; then
  if would "pulsar -p install tidalcycles"; then :
  else "$PULSAR" -p install tidalcycles && ok "installed"; fi
elif [ "$PV" = "$PLUGIN_MIN" ] || [ "$(printf '%s\n%s\n' "$PLUGIN_MIN" "$PV" | sort -V | tail -1)" = "$PV" ]; then
  ok "$PV (>= $PLUGIN_MIN, has event-highlighter.js)"
elif would "upgrade tidalcycles $PV -> $PLUGIN_MIN+"; then :
else
  "$PULSAR" -p install tidalcycles; ok "upgraded from $PV"
fi

# Hydra (visuals, camera input). Installed from GitHub: the package registry
# stops at 0.3.6, behind the repository's line. Its patch below is skipped when
# it is absent.
HV=$(sed -n 's/.*"version": *"\([^"]*\)".*/\1/p' "$HOME/.pulsar/packages/atom-hydra/package.json" 2>/dev/null | head -1 || true)
if [ -n "$HV" ] && [ "$(printf '%s\n%s\n' "$HYDRA_MIN" "$HV" | sort -V | tail -1)" = "$HV" ]; then
  ok "atom-hydra $HV (>= $HYDRA_MIN)"
elif would "pulsar -p install ojack/atom-hydra (have: ${HV:-none})"; then :
else
  "$PULSAR" -p install ojack/atom-hydra && ok "atom-hydra installed from GitHub (was: ${HV:-none})"
fi

# ppm replaces the whole package directory, so local patches must follow it.
# --check asks the patch script which of its edits are present rather than
# announcing an action, so an already-correct install shows nothing pending.
if [ "$CHECK" -eq 1 ]; then
  "$REPO/scripts/pulsar-apply-patches" --check || ok "would: scripts/pulsar-apply-patches"
else
  "$REPO/scripts/pulsar-apply-patches"
fi

# ha-cues lights where the piece is in the code (live/system/pulsar/ha-cues).
# A symlink, so ppm never replaces it and an edit in the repo is the package.
CUES="$HOME/.pulsar/packages/ha-cues"
if [ "$(readlink "$CUES" 2>/dev/null || true)" = "$REPO/live/system/pulsar/ha-cues" ]; then
  ok "ha-cues: linked"
elif would "symlink $CUES -> live/system/pulsar/ha-cues"; then :
else
  ln -sfn "$REPO/live/system/pulsar/ha-cues" "$CUES"; ok "ha-cues: linked"
fi

# ---------------------------------------------- 8. Pulsar settings ---------
step "8. Pulsar settings"
if [ "$CHECK" -eq 1 ]; then
  python3 "$REPO/scripts/pulsar_config.py" --ghci-path "$REPO/live/system/bin/ghci" --check || true
else
  python3 "$REPO/scripts/pulsar_config.py" --ghci-path "$REPO/live/system/bin/ghci"
fi
# The plugin ships no keymap: without bindings, evaluation is menu-only.
KEYMAP="$HOME/.pulsar/keymap.cson"
if grep -q "tidalcycles:eval" "$KEYMAP" 2>/dev/null; then
  ok "keymap: evaluation keys bound"
elif [ -s "$KEYMAP" ] && grep -qv '^[[:space:]]*\(#.*\)\{0,1\}$' "$KEYMAP"; then
  warn "keymap: ~/.pulsar/keymap.cson has bindings but none for tidalcycles --"
  note "        add the macOS block from live/system/pulsar/keymap.cson"
elif would "install live/system/pulsar/keymap.cson as ~/.pulsar/keymap.cson"; then :
else
  mkdir -p "$HOME/.pulsar"; cp "$REPO/live/system/pulsar/keymap.cson" "$KEYMAP"; ok "keymap: installed"
fi

# ------------------------------------------------------------- 9. PATH ----
step "9. livecode on PATH"
BIN="$HOME/.local/bin"
if [ "$(readlink "$BIN/livecode" 2>/dev/null || true)" = "$REPO/live/system/bin/livecode" ]; then
  ok "already symlinked"
elif would "symlink $BIN/livecode -> live/system/bin/livecode"; then :
else
  mkdir -p "$BIN"; ln -sfn "$REPO/live/system/bin/livecode" "$BIN/livecode"; ok "symlinked"
fi
# The tidalcycles plugin spawns `sclang` by name, with no setting for its path,
# and the cask puts nothing on PATH: without this, SuperDirt never starts and
# the console waits for it indefinitely. A wrapper, not a symlink -- sclang finds
# its class library relative to the path it was invoked by, so through a symlink
# it compiles nothing.
SCW="$BIN/sclang"
SCW_BODY="exec \"$SC_APP/Contents/MacOS/sclang\" \"\$@\""
if [ -f "$SCW" ] && grep -qF "$SCW_BODY" "$SCW"; then
  ok "sclang wrapper present"
elif command -v sclang >/dev/null 2>&1; then
  ok "sclang on PATH ($(command -v sclang))"
elif would "write $SCW (wrapper for $SC_APP)"; then :
else
  mkdir -p "$BIN"; printf '#!/bin/sh\n%s\n' "$SCW_BODY" > "$SCW"; chmod +x "$SCW"; ok "sclang wrapper written"
fi
case ":$PATH:" in
  *":$BIN:"*) ok "$BIN is on PATH" ;;
  *) warn "$BIN is NOT on PATH -- add to ~/.zshrc:  export PATH=\"\$HOME/.local/bin:\$PATH\""
     note "(or run live/system/bin/livecode directly)" ;;
esac

# ------------------------------------------------------- 10. warm cache ----
step "10. -O2 object cache"
# ~21 s cold, ~1 s warm. Do it now, never at the start of a set.
if [ "$BUILD" -eq 0 ]; then note "skipped (--no-build)"
elif would "warm the -O2 object cache (printf ':quit' | live/system/bin/ghci)"; then :
else
  N=$(printf ':quit\n' | live/system/bin/ghci 2>&1 | grep -o 'Ok, [0-9]* modules added.' || true)
  ok "${N:-warmed}"
fi

# ---------------------------------------------------------- 11. graph -----
step "11. composer graph"
if [ "$GRAPH" -eq 0 ]; then
  note "skipped -- pass --with-graph. seek \"none\" works without it."
else
  # Asked of the running database, so --check reports a loaded graph as done
  # rather than as pending.
  nodes() { curl -s -u neo4j:password -H 'Content-Type: application/json' \
    -d '{"statement":"MATCH (n) RETURN count(n) AS n"}' \
    http://127.0.0.1:7474/db/neo4j/query/v2 2>/dev/null | grep -o '\[\[[0-9]*\]\]' | tr -cd 0-9 || true; }
  populated() { [ -n "$NODES" ] && [ "$NODES" -gt 0 ] 2>/dev/null; }
  NODES=$(nodes)
  if populated; then
    ok "graph populated ($NODES nodes)"
  elif would "docker compose up -d neo4j; download+load $CORPUS_TAG"; then :
  else
    docker info >/dev/null 2>&1 || die "Docker is installed but not running. Start Docker Desktop and re-run."
    docker compose up -d neo4j
    i=0; while [ $i -lt 40 ] && ! curl -sf -o /dev/null http://127.0.0.1:7474/; do sleep 3; i=$((i+1)); done
    NODES=$(nodes)
    if populated; then
      ok "graph already populated ($NODES nodes)"
    else
      D="$REPO/.stack-work/corpus"; mkdir -p "$D"
      B=https://github.com/OscarSouth/theHarmonicAlgorithm/releases/download/$CORPUS_TAG
      [ -f "$D/ycacl-graph.dump" ] || curl -L --progress-bar -o "$D/ycacl-graph.dump" "$B/ycacl-graph.dump"
      curl -sL -o "$D/SHA256SUMS" "$B/SHA256SUMS"
      ( cd "$D" && shasum -a 256 -c SHA256SUMS ) || die "corpus checksum mismatch"
      # The dump is loaded by the server docker-compose.yml runs.
      IMAGE=$(sed -n 's/^ *image: *//p' "$REPO/docker-compose.yml")
      [ -n "$IMAGE" ] || die "no image named in docker-compose.yml"
      docker compose stop neo4j
      docker run --rm -i -v "$REPO/neo4j/data:/data" "$IMAGE" \
        neo4j-admin database load neo4j --from-stdin --overwrite-destination < "$D/ycacl-graph.dump"
      docker compose up -d neo4j
      ok "corpus loaded"
    fi
  fi
fi

# --------------------------------------------------------- 12. summary ----
FINISHED=1
step "done"
if [ "$CHECK" -eq 1 ]; then
  ok "nothing was written (--check)"
else
  cat <<SUMMARY
  Start the rig with:   livecode          (or live/system/bin/livecode)
                        livecode jv|nano|symphonic  (set the sound module, then start)
                        livecode --attach (re-inject the Q-Link bridge)

  In Pulsar, open this folder, boot TidalCycles and read the console. A healthy
  boot says:
      * custom path configured        -> your ghciPath took
      * found in the current directory -> the right BootTidal.hs
      (no "Compiling" lines)          -> the -O2 object cache is warm
      ${N:-Ok, <n> modules added.}  (as step 10 reported)
      Connected to SuperDirt.
      theHarmonicAlgorithm V3 boot complete.

  If it says "use the default contained in the plugin", the wrong folder is
  open: the session will boot cleanly with NONE of this project's definitions.

  Still machine-specific, by design:
      live/superdirt_startup.scd   s.options.device, ~midiPriorities (the sample
                                   rate follows Audio MIDI Setup)
      Audio MIDI Setup             the interfaces, and the IAC bus if you use it
      live/local/rig.hs            the sound module; "livecode jv|nano|symphonic" writes it
SUMMARY
fi
