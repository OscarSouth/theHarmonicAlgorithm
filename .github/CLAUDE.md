<!-- The working agent instructions for this repository. The root-level
CLAUDE.md is gitignored and holds one line — `@.github/CLAUDE.md` — so
Claude Code loads this file via its import mechanism. On a fresh clone:
`echo '@.github/CLAUDE.md' > CLAUDE.md` -->

# theHarmonicAlgorithm - Agent Guidelines

## Project Overview

A Haskell library for generating harmonic progressions trained on the Yale Classical Archives Corpus (YCACL). Uses Neo4j graph database for storing cadence transitions and integrates with TidalCycles for live music coding.

## Architecture

Four-layer system following Wiggins' Creative Systems Framework (R→E→T). For the full architecture, see [documents/ARCHITECTURE.md](documents/ARCHITECTURE.md).

Key directories:
- `src/Harmonic/Rules/Types/` - Music theory primitives (Pitch, Harmony, Progression)
- `src/Harmonic/Rules/Constraints/` - Filtering and validity rules (Filter, Overtone)
- `src/Harmonic/Rules/Import/` - Data ingestion pipeline (CSV, Transform, Graph)
- `src/Harmonic/Evaluation/` - Scoring and database queries (Dissonance, VoiceLeading, Query, Markov)
- `src/Harmonic/Traversal/` - Probabilistic selection
- `src/Harmonic/Framework/` - Builder (R→E→T orchestration)
- `src/Harmonic/Interface/Tidal/` - TidalCycles interface (Bridge, Arranger, Groove, Recall, Instruments, Utils, Motif, Display, Devices/)
- `test/` - HSpec + QuickCheck test suite
- `live/` - TidalCycles scripts and boot configuration

## Guiding Principles

### 1. Minimize Code and Complexity
The overarching goal is to minimize code and complexity while facilitating the core TidalCycles interfaces. Before adding code, ask:
- Is this strictly necessary for the current functionality?
- Can this be achieved more simply?

### 2. Suspect All Existing Code
Previous AI agents may have introduced:
- Unnecessary/hallucinated logic
- Stubbed-out required functionality
- Incorrectly modernized implementations

**Every detail of structure, design, and implementation should be examined.** Nothing is concrete until final completion.

### 3. Tests Are Not Infallible
Test suites should be **interrogated and changed** to accommodate actual requirements. Tests may:
- Test incorrect behavior
- Be missing critical cases
- Have been added speculatively by previous agents

### 4. Composer Specification
Composer specification is fully implemented end-to-end:
- `"*"` aggregates all composers (sum of edge weights)
- `"bach"` or `"debussy"` filters by single composer
- `"bach:30 debussy:70"` blends multiple composers with weighted scoring
- **Composer names are case-insensitive** — `"Bach"`, `"BACH"`, `"bAcH"`, `"bach"` all match the corpus identically (case-folded at parse and lookup).
- `parseComposerWeights` parses blend strings; `resolveWeights` multiplies blend × edge weights

## Pre-Work Checklist

**Before starting ANY work, execute these steps:**

```bash
# 1. Ensure Neo4j is running
docker compose up -d neo4j

# 2. Verify Neo4j is accessible
curl -s http://localhost:7474 > /dev/null && echo "Neo4j OK" || echo "Neo4j FAILED - do not proceed"

# 3. Verify project builds
stack build

# 4. Run test suite to establish baseline
stack test
```

Only proceed if all checks pass.

**For offline-only verification (no Neo4j):**

```haskell
-- In stack ghci:
import Harmonic.Lib
let start = initCadenceState 0 "C" [0,4,7]
prog <- genSilent start 4 "none" 0.5 hContext
print prog   -- Should show 4-chord progression
-- The test suite needs no graph: stack test
```

## Development Workflow: Vertical Slices

**CRITICAL**: All changes must be delivered in vertical slices - the minimum deliverable working and verifiable unit.

### Slice Workflow

1. **Identify** the smallest atomic change that can be independently verified
2. **Implement** only that slice
3. **Verify** using BOTH verification methods below
4. **Commit** (if requested) only after verification passes
5. **Repeat** for the next slice

### What Constitutes a Slice

- A single function implementation
- A single type definition with its instances
- A single test case addition
- A single bug fix
- A single refactor of one function

**NOT a slice**: Multiple unrelated changes, or changes that span multiple modules without clear dependency.

## Mandatory Verification

**EVERY slice MUST be verified before moving to the next slice.**

### Verification Method A: Test Suite

Run the full test suite after every change:

```bash
stack test
```

Expected: All tests pass. Any failures must be fixed before proceeding.

### Verification Method B: GHCi REPL

For any code that affects runtime behavior, verify interactively:

```bash
stack ghci theHarmonicAlgorithm:lib << 'EOF'
:set -XOverloadedStrings
import Harmonic.Lib

-- Example verification for Pitch module:
import Harmonic.Rules.Types.Pitch
transpose 5 (P 7)  -- Should yield P 0 (wraps mod 12)

-- Example verification for Harmony module:
import Harmonic.Rules.Types.Harmony
toFunctionality [0, 4, 7]  -- Should yield "maj"

-- Example verification for generation:
import Harmonic.Framework.Builder
let ctx = harmonicContext "*" "*" "*"
-- Further generation tests as needed

:quit
EOF
```

### REPL Verification Examples by Module

#### Pitch (src/Harmonic/Rules/Types/Pitch.hs)
```haskell
import Harmonic.Rules.Types.Pitch
mkPitchClass 14 -- P 2 (wraps mod 12)
transpose 7 (P 5)  -- P 0
interval (P 3) (P 7)  -- P 4
```

#### Harmony (src/Harmonic/Rules/Types/Harmony.hs)
```haskell
import Harmonic.Rules.Types.Harmony
toFunctionality [0, 4, 7]   -- "maj"
toFunctionality [0, 3, 7]   -- "min"
toFunctionalityChord [0, 4, 7, 11]  -- "maj7"
```

#### VoiceLeading (src/Harmonic/Evaluation/Scoring/VoiceLeading.hs)
```haskell
import Harmonic.Evaluation.Scoring.VoiceLeading
-- Test voice leading cost calculations
```

#### Progression (src/Harmonic/Rules/Types/Progression.hs)
```haskell
import Harmonic.Rules.Types.Progression
-- Test progression combinators
```

#### Builder (src/Harmonic/Framework/Builder.hs)
```haskell
import Harmonic.Lib

-- Create context and starting state
let start = initCadenceState 0 "C" [0,4,7]

-- Offline test (no Neo4j required)
prog <- genSilent start 4 "none" 0.5 hContext
print prog  -- Should show 4-chord progression

-- Online test (requires Neo4j)
prog <- genSilent start 4 "*" 0.5 hContext
print prog  -- Should show 4-chord progression

-- Test different verbosity levels (online): the modifier chain is the
-- interactive surface, and its traces print a "Mode:" line
s1 <- seek "*" $ cue start $ len 4 $ entropy 0.5 $ gen'    -- per-step musical context
s2 <- seek "*" $ cue start $ len 4 $ entropy 0.5 $ gen''   -- full traces

-- genE family (polytonal: the gen foundation walk plus two partner triad chains)
s  <- seek "*" $ cue start $ len 8 $ entropy 0.3 $ genE'   -- per-bar layer table
s' <- seek "*" $ entropy 0.3 $ genFrom s 3 5               -- family-aware: a genE source regenerates as genE
c4 <- lead' "Eb Gb Bb Db"                                  -- explicit 4-note cue (Eb m7) for gen, whose walk reads it through its triad shadow; a genE cue is a triad
-- Offline: seek "none" works (partner chains fall back to the enumeration tiers).
```

#### Interface (src/Harmonic/Interface/Tidal/Bridge.hs)
```haskell
import Harmonic.Lib

-- Generate a progression first (requires Neo4j)
let ctx = harmonicContext "*" "*" "*"
let start = initCadenceState 0 "C" [0,4,7]
prog <- genSilent start 4 "*" 0.5 ctx

-- Test voicing functions (Progression -> [[Int]])
flow prog             -- smoothest voice leading, any inversion
root prog             -- root pitch classes (bass line)
fund prog             -- harmonic roots (inversion-invariant)

-- Pattern lookup takes a ProgressionContext (modulo wrap)
let pc = fromProgression prog
lookupChord pc 0      -- First chord
lookupChord pc 4      -- Wraps to index 0 (infinite cycling)

-- Test arrange with kinetics (single-state form = constant signals)
let k = iK 120 [at 0 1 1 pc] (rep pc 1)
arrange (0,1) k (-9,9) T flow id ["0 1 2 3"]
```

#### Arranger (src/Harmonic/Interface/Tidal/Arranger.hs)
```haskell
import Harmonic.Lib

-- Generate progression first
let ctx = harmonicContext "*" "*" "*"
let start = initCadenceState 0 "C" [0,4,7]
prog <- genSilent start 8 "*" 0.5 ctx

-- Test progression combinators (they take a ProgressionContext)
let s = fromProgression prog
rotate 2 s            -- Rotate left by 2 bars
excerpt 1 4 s         -- Bars 1-4 (1-indexed, inclusive; wraps only when start > end)
fuse [s, s]           -- Concatenate progressions

-- Test voicing strategies
grid prog             -- Root locked in bass, smooth uppers (cyclic DP)
flow prog             -- Smoothest voice leading, any inversion (cyclic DP)
lite prog             -- Literal intervals, register-normalized only
root prog             -- Bass pitch class per bar (bass lines)
```

## Neo4j Database (REQUIRED)

**Neo4j must be running for ALL verification.** Start before any work:

```bash
docker compose up -d neo4j
```

Connection: HTTP Query API at `http://localhost:7474` with credentials `neo4j/password` (override base URL per-process with `HA_NEO4J_URL`)

Verify Neo4j is accessible before starting work:
```bash
curl -s http://localhost:7474 > /dev/null && echo "Neo4j running" || echo "Neo4j NOT running"
```

## Build Commands

```bash
stack build     # Compile library
stack test      # Run test suite (MANDATORY after changes)
stack ghci      # Interactive REPL for verification
stack run       # Populate the classical :Cadence graph (needs the YCACL artefact; README §2 loads the published dump instead)
stack run -- jazz   # Populate the jazz :Change graph (corpus path: HA_JAZZ_CORPUS)
```

## Code Conventions

### Zero-Form Invariant
All Cadence objects store intervals in zero-form `[P 0, ...]` (relative, pitch-agnostic). This is enforced at:
- Neo4j query results
- `toCadence` conversion
- Fallback generation

### Type Safety
- `PitchClass` is a newtype with Z12 algebra
- Use `mkPitchClass` or a numeric literal (both reduce mod 12); the raw `P` constructor does not
- Never use raw integers where `PitchClass` is expected

### Layer Boundaries
- Layer B (Brain) modules must not import from Layer C or D
- Layer C (Hands) may import from B but not D
- Layer D (Voice) may import from B and C
- Ingestion (`Rules/Import/`) is a side branch that reads `Evaluation/`; the jazz namer (`Rules/Import/Jazz.hs`) is read from every layer

## Test Organization

Tests mirror source structure: a module's tests are in `test/Harmonic/<path>/<Module>Spec.hs`, registered in `test/Spec.hs`. Not every module has one (the report modules, `Motif`, `Instruments`, `CSV`, `Markov`, `Config` and three device maps have none), and a few share a spec or have two:
- `Framework/Builder` and its parts: `BuilderSpec.hs` (the triad walk, contexts, `genFrom`, `attempt`), `BuilderPSpec.hs` (the strata walk), `PolyGenSpec.hs` (genE)
- `Evaluation/Scoring/ProgressionSpec.hs` scores whole progressions; `Rules/Types/ProgressionSpec.hs` is the progression monoid and its splices
- `Interface/Tidal/Devices/*Spec.hs` for the rigs

No test needs Neo4j: the suite and CI run without a graph, and the graph is exercised only at the prompt (`seek "*"`).

When adding new functionality:
1. Add corresponding test in the appropriate Spec file
2. Run `stack test` to verify the test initially fails (TDD) or passes
3. Implement the feature
4. Run `stack test` to verify all tests pass

## Regenerate In Place

V3.0.0 includes a strata-aware partial-regeneration flow: rebind a `ProgressionContext` from `genFrom s start end` to regenerate a contiguous range of bars in place while keeping the chord of every other bar exactly as it was (the scale layers are worked out again over the whole progression). Worked live example: `live/local/perform/regen.tidal` (gitignored local material).

### Semantics

- **Range** `s e` is 1-indexed and wrap-aware. `genFrom s 4 2` on a 5-bar progression regenerates bars 4, 5, 1, 2 (in walk order) and keeps bar 3.
- **Cue is auto-inferred** from the bar before `s` (wrap-aware: when `s = 1`, the cue is bar `N`), with its movement restamped as the motion into it. Override with `cue start $ genFrom s 3 4` (the strata family keeps its inferred cue).
- **Dispatch** keys on `pcFamily`:
  - `FStrata` → strata-aware path (`FromProgPC`): all three layers (triad / strata / mode) regenerate coherently; the `e → e+1` seam preserves walk-graph validity under `Strata.allowedNext` via a one-step lookahead on the final regenerated bar; the mode layer is then recomputed over the whole spliced walk (kept bars keep chord and strata, their mode may change).
  - `FPoly` → polytonal path (`FromProgPoly`): regenerates the foundation range plus both partner chains, seeded from the kept partner bars before the range; the source's S/M labelling is preserved.
  - any other family → triad-first path (`FromProg`): regenerates the triad layer via the standard R→E→T pipeline; splices via `spliceProgression` with seam movement-fix, then re-derives the chordscale S/M layers over the WHOLE spliced progression (key boundaries are global). The jazz path (`FromProgJ`) does the same re-derivation after its splice.
- Composes with the usual modifier chain (`cue`, `len`, `seek`, `entropy`, `tonal`, `attempt`).

### Multi-attempt rank-and-select (`attempt N K`)

`attempt N K` wraps any generation modifier chain in a rank-and-select pass: produces up to `K` attempts, stops early once `N` *viable* progressions have been collected, returns the single highest-scoring one. Applies uniformly to `gen`, `genI`/`genP`, `genFrom`, etc.

A generation is **viable** iff `psModeValidity >= 1.0` (structural — always true for walk-generated progressions) AND `totalScore >= _gcViabilityFloor` (default `0.5`, exposed via the `viability T` modifier). Measured at entropy 0.4 over 8 and 16 bars (160 online attempts each of `gen`, `genE`, `genJ` and `genP`; offline, 40 of `gen` and 20 each of `genE` and `genP`): the floor turns away about 1 `gen` or `genE` attempt in 80, 1 `genP` attempt in 4 (online and offline alike, and more at 8 bars than at 16), and no `genJ` attempt or offline `gen` or `genE` attempt, so `attempt 3 12` stays reliable; a `genP` chain that wants more of its attempts kept sets `viability` lower.

When `_gcSeek != "none"`, `generateBest` opens one graph source for the whole run of `gen`, `genE` or `genP` (`sourceFor`, memoised): every attempt's walk and the scorer read through it, so a node is fetched and resolved under the blend once (`genJ` opens the graph for each attempt and scores through a cache of the `:Change` graph). Each attempt is scored via `scoreProgressionOnline` and ranked with `defaultWeights` (cadence-favourability dominant: 0.5 cf, 0.25 each on rm/vl; mode validity is a hard gate, not a weight — it is structurally 1.0 on every walk output). When `_gcSeek == "none"`, scoring stays pure and uses `defaultWeightsOffline` (0.5 rm / 0.5 vl). Root motion is measured between harmonic roots (`frameRoot`; between basses for `genJ`), and voice leading is the mean over the edges of the cheapest close-position connection (both bars folded into one octave, the fold tried at all twelve pitch classes, costed by `voiceLeadingCost`): an edge costing 1.0 scores full marks and one costing 4.5 none. Under an active `rise`/`fall`, the attempt that kept the direction on most of its own steps wins before the total is consulted (`directionViolations`). Neo4j-unreachable while online surfaces one line naming the address and the way out; generation gives up on a graph that does not answer within 3 s (`connectNeo4jLive`).

Per-edge cadence-favourability is a hybrid of corpus presence (0.5 base) plus within-source share (up to 0.5 bonus), so a transition that's in the corpus AT ALL contributes meaningfully even when it's one of many valid choices from its source. Calibration based on observed per-source-prior distribution from a live data probe (rationale documented in `Scoring/Progression.hs` `edgeScore`).

When `attempt N K` is paired with Verbose verbosity (`gen''` and any `''`-suffixed alias: `genP''`, `genI''`, `genVI''` …), Builder prints a full multi-attempt scoreboard after generation — one row per attempt with rm/vl/cf/mv/total scores, viable marker, truncated chord sequence, and a `← PICK` marker on the winner. Silent (`gen`) and Standard (`gen'`) output is unchanged regardless of `attempt`; the scoreboard is suppressed for the no-op `attempt 1 1` even at Verbose.

Multi-attempt mode prints **exactly one progression block** — the winner's — regardless of `K`, at the caller's verbosity (Silent → grid only; Standard → per-step musical context + grid; Verbose → verbose trace + grid + scoreboard). The K-attempt loop suppresses every per-attempt emission via `singlePassExecPCWithDiag`, and `emitFinalised` is called once on the chosen winner. For `genFrom` (both legacy `FromProg` and strata `FromProgPC`), the printed grid is the **full spliced progression**, not the regen segment — the caller sees the source with the new bars in place.

Multi-attempt invocations open with a single `composing ..` line printed immediately (before the K-attempt loop blocks), so users get instant feedback while online generation runs. The loop collects per-step diagnostics at the caller's verbosity for every attempt and renders the winner's via `emitFinalised`, so the winner's `gen'` / `gen''` trace shows every bar — not just the starter.

```haskell
s  <- seek "*" $ attempt 3 12 $ entropy 0.4 $ genI
s' <- seek "*" $ attempt 3 12 $ entropy 0.4 $ genFrom s 3 4
s' <- seek "*" $ attempt 3 12 $ entropy 0.4 $ genFrom'  s 3 4  -- Standard trace
s' <- seek "*" $ attempt 3 12 $ entropy 0.4 $ genFrom'' s 3 4  -- Verbose trace + scoreboard

-- Tune the viability floor explicitly:
s  <- seek "*" $ viability 0.7 $ attempt 5 24 $ gen   -- stricter, more searching

-- Recover original "structural-only" viability:
s  <- seek "*" $ viability 0.0 $ attempt 3 12 $ gen
```

### Mode-invariant note (Phase 1 background)

Walk-driven generation is proven (via induction over `Strata.allowedNext` + `pickPartner`) to never produce `ModeInvalid`: `relStrata` and `absStrata` only narrow the `allowedNext` pool, and a tristrata lock that leaves the starting strata out refuses to start. There is no Aeolian fallback for a non-classifying overlap. If a future code path pairs two strata whose union is not seven notes (two strata of one tristrata always make seven), the overlap is stored faithfully in `modeLayer` as it stands — no masquerade. Downstream code (walking bass, voicings) consumes the chroma directly, so the failure mode is "one bar plays from a 6-PC mode set" rather than a runtime crash or a silent musical fabrication.

## Common Verification Scenarios

### After modifying Pitch.hs
```bash
stack test --test-arguments="--match Pitch"
```
Then REPL verify:
```haskell
import Harmonic.Rules.Types.Pitch
-- Test your changes
```

### After modifying Builder.hs
```bash
stack test --test-arguments="--match Builder"
```
Then REPL verify with actual generation (requires Neo4j).

### After modifying Bridge.hs
```bash
stack test --test-arguments="--match Bridge"
```
Then REPL verify pattern lookup behavior.

## Example: Working Through a Slice

**Task**: Add a new function `invertChord` to Harmony.hs

**Slice 1**: Add the function signature and implementation
```haskell
-- In src/Harmonic/Rules/Types/Harmony.hs
invertChord :: Chord -> Int -> Chord
invertChord (Chord intervals) n = Chord (rotate n intervals)
```

**Verify Slice 1**:
```bash
# Test suite
stack test

# REPL verification
stack ghci theHarmonicAlgorithm:lib << 'EOF'
:set -XOverloadedStrings
import Harmonic.Rules.Types.Harmony
invertChord (Chord [P 0, P 4, P 7]) 1  -- Should show first inversion
:quit
EOF
```

**Slice 2**: Add test case (only after Slice 1 verified)
```haskell
-- In test/Harmonic/Rules/Types/HarmonySpec.hs
it "inverts chord correctly" $
  invertChord (Chord [P 0, P 4, P 7]) 1 `shouldBe` Chord [P 4, P 7, P 0]
```

**Verify Slice 2**:
```bash
stack test --test-arguments="--match invert"
```

Only after BOTH slices pass verification is the feature complete.

## Checklist Before Completing Any Task

- [ ] Change implemented in smallest possible slice
- [ ] `stack test` passes
- [ ] REPL verification confirms expected behavior
- [ ] No unnecessary code or complexity added
- [ ] No unrelated changes included
- [ ] Layer boundaries respected
- [ ] Tests updated if they were incorrect
