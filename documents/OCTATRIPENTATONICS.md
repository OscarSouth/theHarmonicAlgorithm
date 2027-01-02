# Octatripentatonic Framework

The octatripentatonic framework is a *semidiatonic* construct built from
eleven canonical pentatonic **strata** and twelve curated **tristrata** —
groups of three strata whose pair-unions are all 7-note diatonic subsets and
whose three-way union is exactly the eight-tone set `[1,2,4,6,7,9,10,11]`
(omitting `[0,3,5,8]`, E-minor base).

This document covers both the theory and the codebase surface introduced by
the `genP` paradigm.

## Theory

### Eight-tone union, four-tone omission

Every curated tristrata spans the same eight pitch classes:

```
union     = [1, 2, 4, 6, 7, 9, 10, 11]
omission  = [0, 3, 5, 8]
```

E-minor-base chroma applies throughout — the numbers above are absolute
pitch classes with C as 0 (stratum II, [1, 2, 4, 6, 9], is C# D E F# A).

### Pentatonic families

Four ancestral pentatonic shapes recognised throughout the legacy theory,
exposed as `Harmonic.Rules.Types.Scale.PentaFamily`:

| Family       | Chroma (rooted at 0)     |
|--------------|--------------------------|
| `MajorPenta` | `[0, 2, 4, 7, 9]`        |
| `Okinawan`   | `[0, 4, 5, 7, 11]`       |
| `Iwato`      | `[0, 1, 5, 6, 10]`       |
| `Kumoi`      | `[0, 2, 3, 7, 9]`        |

`MajorPenta` is the vocabulary of the chordscale S layer (gen/genJ —
see [CHORDSCALE.md](CHORDSCALE.md)); the other three families remain
reference vocabulary.

### Eleven canonical strata (Roman I–XI)

| Label | Prime-form chroma   | Dissonance |
|-------|---------------------|-----------:|
| I     | `[2, 4, 6, 7, 11]`  | 47         |
| II    | `[1, 2, 4, 6, 9]`   | 46         |
| III   | `[1, 2, 4, 6, 11]`  | 53         |
| IV    | `[2, 4, 6, 7, 9]`   | 52         |
| V     | `[1, 2, 4, 7, 9]`   | 68         |
| VI    | `[1, 2, 4, 7, 11]`  | 72         |
| VII   | `[2, 4, 6, 7, 10]`  | 71         |
| VIII  | `[1, 2, 6, 7, 9]`   | 74         |
| IX    | `[1, 2, 6, 7, 11]`  | 75         |
| X     | `[1, 2, 6, 7, 10]`  | 72         |
| XI    | `[1, 4, 6, 7, 10]`  | 91         |

### Twelve curated tristrata (Records 1–12)

| #  | Roman triad   | Dissonance sum |
|----|---------------|---------------:|
| 1  | I-V-X         | 187            |
| 2  | II-VI-X       | 190            |
| 3  | III-V-VII     | 192            |
| 4  | III-V-X       | 193            |
| 5  | IV-VI-X       | 196            |
| 6  | I-V-XI        | 206            |
| 7  | II-VI-XI      | 209            |
| 8  | III-V-XI      | 212            |
| 9  | V-VII-IX      | 214            |
| 10 | IV-VI-XI      | 215            |
| 11 | V-IX-XI       | 234            |
| 12 | VI-VIII-XI    | 237            |

Per-tristrata details (including the three pair-union modes) are derivable
live: `Sc.strataChroma`, `Sc.tristrataOf` and the dissonance scorer
reproduce every row of this table from the vocabulary itself.

### Tristrata-containment index

Each strata label appears in several tristratas at a specific position (1,
2, or 3). This index drives the adjacency set used by the `genP` traversal.

| Strata | Tristratas (`index:position`) |
|--------|-------------------------------|
| I      | 1:1, 6:1                      |
| II     | 2:1, 7:1                      |
| III    | 3:1, 4:1, 8:1                 |
| IV     | 5:1, 10:1                     |
| V      | 1:2, 3:2, 4:2, 6:2, 8:2, 9:1, 11:1 |
| VI     | 2:2, 5:2, 7:2, 10:2, 12:1     |
| VII    | 3:3, 9:2                      |
| VIII   | 12:2                          |
| IX     | 9:3, 11:2                     |
| X      | 1:3, 2:3, 4:3, 5:3            |
| XI     | 6:3, 7:3, 8:3, 10:3, 11:3, 12:3 |

### The "semidiatonic" framing

Any two strata of a tristrata union to a 7-note diatonic set classified via
the 28-mode taxonomy (`Harmonic.Rules.Types.Scale.ModeQuality`): diatonic
in the wide sense, a mode of the major, harmonic minor or harmonic major
scale. The taxonomy's fourth family, the melodic minor, is the union of
no two strata. The third
strata adds a single extra PC, taking the union from diatonic (7) to
octatripentatonic (8).

## Applied — code surface

### Types (`Harmonic.Rules.Types.Scale`)

```haskell
data PentaFamily = MajorPenta | Okinawan | Iwato | Kumoi
data Pentatonic  = Pentatonic { pentaFamily :: PentaFamily, pentaRoot :: PitchClass }

data ModeQuality = Ionian | Dorian | ... | LocBb7   -- 28 constructors
data Mode        = Mode { modeQuality :: ModeQuality, modeRoot :: PitchClass }

data StrataLabel = I | II | ... | XI                -- 11 constructors
data Tristrata   = Tristrata { ts1, ts2, ts3 :: StrataLabel }

strataChroma      :: StrataLabel -> [PitchClass]
strataDissonance  :: StrataLabel -> Int
validTristrata    :: [Tristrata]                    -- 12 canonical
tristrataIndex    :: Int -> Tristrata               -- 1..12
tristrataOf       :: StrataLabel -> [(Tristrata, Int)]
tristrataModes    :: Tristrata -> (Maybe Mode, Maybe Mode, Maybe Mode)
parseTristrataList, parseRelStrata, parseAbsStrata  -- string surface
```

### `ProgressionContext` (`Harmonic.Rules.Types.ProgressionContext`)

Three bar-aligned layers, per-bar provenance and a family stamp:

```haskell
data Layer = T | S | M | TS | TM | SM | TSM | PT   -- Triad, Strata, Mode (M, not D — avoids NoteName.D clash); pair/triple unions; PT = tones all three share

data ProgressionContext = ProgressionContext
  { triadLayer   :: Progression
  , strataLayer  :: Progression
  , modeLayer    :: Progression
  , pcProvenance :: Maybe (Seq (Tristrata, StrataLabel))
  , pcFamily     :: Family
  }
```

### Strata-first traversal (`Harmonic.Framework.Builder.Strata`)

Pure helpers that decide which `(strata, tristrata)` pair a bar is drawn
from given the previous bar's assignment and the `hcTristrata` allow-list:

| Helper | Role |
|--------|------|
| `adjacentInTristrata` | In-tristrata circular neighbourhood `{p-1, p, p+1}`: in a three-strata cycle, every member |
| `allowedNext`         | Candidate pool for the next bar |
| `initialPlacement`    | Bar 1: the starting strata in the least dissonant allowed tristrata that holds it; none when the lock holds no such tristrata |
| `modeForTriad`        | Bar's mode: pair-union classification pinned to the triad's root |
| `stepWeight`          | A candidate's weight in the draw, from the walk's three leans |
| `selectNextSeeded`    | Seeded draw from the pool by those weights |

### `genP` paradigm (`Harmonic.Framework.Builder`) — filter over R→E→T

`genP` is **a per-bar filter layer over the existing R→E→T pipeline**, not
a parallel generator — though note the whole strata walk is itself a
traversal, computed up front before any bar generates, which then *defines*
each bar's R (see `ARCHITECTURE.md` §2 on pipeline-order deviations). Each
bar:

1. The strata walk draws `(s_i, t_i)` via `Strata.initialPlacement` +
   `Strata.allowedNext`/`Strata.selectNextSeeded`, optionally narrowed by
   `relStrata` / `absStrata`. The pool for a bar holds every way on from
   the bar before: staying on its strata, or moving to a strata that
   shares a tristrata with it, in each allowed tristrata that holds
   both. The draw is weighted by three leans, each a multiplier on a
   candidate's cost, so below 1 favours and above 1 disfavours:
   `sameBoost` on staying on the strata, `flipBoost` on returning to the
   strata of two bars before, `triBoost` on keeping the tristrata. A
   candidate is drawn in proportion to the inverse of its cost, and with
   every lean at 1 the draw is even.
2. The `HarmonicContext`'s `_hcOvertones` is narrowed to the 5-PC
   `strataChroma s_i` (prime-notation string). `parseContextOnce` rebuilds
   `ParsedContext`; every other R rule (key, roots, pedal, drift,
   inversion-spacing) continues to apply on top.
3. `stepChainBody` runs the normal R→E→T step: graph transitions from
   Neo4j (when `seek "bach:…"`) + `consonanceFallbackParsed` for missing
   coverage. The leans act on the strata walk alone; scoring and gamma
   selection inside a bar are those of `gen`.
4. Single-strata containment is guaranteed by construction — every triad
   produced belongs to the narrowed overtone set.

Measured over 40 walks of 32 bars from each strata, the defaults
(0.90 / 0.80 / 0.70) stay on a strata 35% of the time, return to the
strata of two bars before 14% and keep the tristrata 38%, against 33%,
11% and 30% with no lean: a walk that roams the lattice, about eight
strata and ten tristrata in 32 bars. `triBoost 0.2` keeps the tristrata
65% of the time and `0.05` 88%; `sameBoost 0.3` stays 62%; `flipBoost
0.2` returns 36%. `sameBoost 100 $ triBoost 0.01` gives a walk that
changes strata every bar and all but never leaves its tristrata.

`genP` is seeded by a `StrataLabel`, not a `Tristrata` — the active
tristrata is free to move between any of the twelve corpus tristratas
that contain the current strata. A lock (`hcTristrata`) that holds none
of the seeding strata's tristrata prints `⚠ strata … is in none of the
locked tristrata` and returns an empty progression.

Uncued, `genP` draws a root-position starting triad from inside the seeding
stratum, so `genI` to `genXI` need no `cue`. A given cue is never swapped
for another: one that escapes the stratum (or holds other than three tones)
prints `⚠ invalid starting state` with the pitch classes outside the
stratum and the triads the stratum admits, and returns an empty
progression.

```haskell
genP     :: StrataLabel -> GenConfig
genP'    :: StrataLabel -> GenConfig    -- standard verbosity
genP''   :: StrataLabel -> GenConfig    -- verbose verbosity

-- 33 ergonomic aliases: {genI..genXI} × {primary, ', ''}
genVI    :: GenConfig                   -- = genP VI
```

Modifier chain:

```haskell
hcTristrata :: String -> HarmonicContext -> HarmonicContext
-- ""       = all 12 tristratas allowed (default)
-- "5"      = lock to tristrata #5 (IV-VI-X)
-- "1 2 5"  = whitelist
-- "[1,2,5]" = bracket form

relStrata :: String -> GenConfig -> GenConfig
-- Per-bar position (1..3) within the dynamically-changing active tristrata.
-- Sets _gcLenOverride to the list length.

absStrata :: String -> GenConfig -> GenConfig
-- Per-bar absolute strata label. Sets _gcLenOverride to the list length.

sameBoost, flipBoost, triBoost :: Double -> GenConfig -> GenConfig
-- The walk's leans (defaults 0.90 / 0.80 / 0.70): below 1 favours staying
-- on the strata, returning to the strata of two bars before, keeping the
-- tristrata; above 1 disfavours it. 1.0 removes the lean.
```

Both lists narrow the walk's pool and never widen it: a bar whose entry
shares no tristrata with the bar before stays on that bar's strata and
is named in a `⚠ strata pattern` line. Bar 1 is the strata the `gen` label names, so a
list that begins elsewhere is told so (`⚠ absStrata: the pattern begins
on …`).

Live-coding recipes (offline examples — use `"none"` to skip Neo4j):

```haskell
-- Single-strata entrypoint: 6 bars seeded from VI.
pc <- seek "none" $ len 6 $ genVI

-- Lock to a tristrata.
let ctx = hcTristrata "5" hContext
pc <- seek "none" $ tonal ctx $ len 6 $ genVI

-- Per-bar relative strata (auto-sets length to 6).
pc <- seek "none" $ relStrata "1 1 2 2 3 3" $ genVI

-- Per-bar absolute strata (auto-sets length to 3).
pc <- seek "none" $ absStrata "I V X" $ genI
```

### Live-coding helpers (`Harmonic.Interface.Tidal.OctatripentatonicT`)

```haskell
renderTristrataReport :: ProgressionContext -> Maybe String
genPReport            :: ProgressionContext -> IO ()
```

`genPReport` takes a bound `genP` result and prints both the per-bar
`(tristrata, strata)` provenance and the triad-layer `Show` output.

### Progression-transformation rules

| Kind | Combinators | Behaviour |
|------|-------------|-----------|
| Bar-aligned | `rotate`, `excerpt`, `reverseP`, `expandP`, `transposeP` by octaves | Whole bars are reordered or repeated across all three layers and the provenance together (`liftPCAligned`); provenance and family travel with the bars, so `genFrom` still regenerates the result as strata material |
| Joining | `fuse`/`fuse2`, `interleave` | `fuse` sets contexts end to end and `interleave` alternates their bars; provenance is kept only when both sides carry it, and the family only when both are the same |
| Bar-substituting | `insert`, `switch`, `clone` | A bar is replaced (`liftPCSubst`); provenance is dropped and the result walks and voices as plain triad material |
| Pointwise | `transposeP` by any other interval | Every layer moves (`liftPC`); provenance is dropped, since the strata of the transposed bars are other strata |
| Voicing | `grid`, `flow`, `lite`, `literal`, `root`, `fund` | Turn one `Progression` into pitches; the caller (`arrange`, an instrument) names the layer they are given. `subKick` reads T |
| Progression-level | `progOverlap*`, `spliceProgression`, `fixMovementAt` | Work on one `Progression` and never see a context |

`extract` returns one bar as a `CadenceState`, and `fromChords` builds a
context with no provenance.

## Cross-references

* `ARCHITECTURE.md` — four-layer R→E→T layering.
* `test/Harmonic/Framework/BuilderPSpec.hs` — invariant tests.
* `test/Harmonic/Rules/Types/ScaleSpec.hs` — vocabulary tests.

## Status (V3.3.0)

Landed:

* Vocabulary (`Scale.hs`, `ProgressionContext.hs`).
* `ProgressionContext` widening of the `gen` family.
* `genP` as a **filter over R→E→T** — per-bar `_hcOvertones` narrowing
  to the strata's chroma, over a strata walk drawn by its three leans.
* `hcTristrata` + `relStrata` / `absStrata` / `sameBoost` / `flipBoost` /
  `triBoost` modifiers.
* 33 live-coding aliases (`genI..genXI` × `{primary, ', ''}`).
* `Interface/Tidal/OctatripentatonicT` helpers.
* Live-script migration (467 pitched-instrument calls in 58 `.tidal`
  files prefixed with `T`).
* Per-bar diagnostics for `genP'` / `genP''`. Standard verbosity
  prints a per-bar block showing the triad selection + active strata
  (5 PCs) + classified mode (7 PCs) + tristrata identity.

### Per-bar diagnostic shape (genP')

Each bar is a three-line block sharing four aligned columns (label,
identifier, info, chroma). The tristrata identity is merged into the
strata line's info column as `#N (ts1-ts2-ts3)`.

Chord names use slash notation (`A maj/F#` for inversions) and exact
legacy `toMode` mode-quality strings (`Ionian`, `Mixo_b6`, `Lyd_Aug_#2`,
etc.). Every bar picks a single 'EnharmonicSpelling' via
`H.inferSpelling` on the mode chroma (triad-root-first) — the **same
tooling** that the chord progression print uses for chord naming — and
threads it through chord name, strata chroma, mode root, parent-key
root, and mode chroma. This keeps the whole bar block in one coherent
accidental system: `F# Phrygian (D Major)` renders as `{F# G A B C# D E}`
rather than `{Gb Ab Bbb Cb Db Ebb Fb}`; the chord itself also spells in
that bar's context (`G min/A#` under B Harmonic Minor rather than
`G min/Bb`).

```
Strata walk: E → 8 bars (entropy 0.5)
━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
    1:         E → A           A 6no3                [fallback] γ=8
    strata     II              #2 (II-VI-X)          {A C# D E F#}
    mode       A Mixolydian    (D Major)             {A B C# D E F# G}

    2:         A → Bb          Bb 6#5no3             [fallback] γ=10
    strata     X               #2 (II-VI-X)          {Bb Db D Gb G}
    mode       Bb Lyd_Aug_#2   (D Harmonic Major)    {Bb Db D E Gb G A}

    3:         Bb → B          B sus2/4no5           [fallback] γ=5
    strata     VI              #2 (II-VI-X)          {B C# D E G}
    mode       B Harm_Min      (B Harmonic Minor)    {B C# D E F# G A#}
  …
━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

|= offline =| harmonic traversal (fallback only — no graph) -> …
   entropy 0.5 | overtones * | key * | roots *

   1   ||   A 6no3        |   Bb 6#5no3     |   B sus2/4no5   |   ...
```

The chord-grid footer is unchanged from `gen` — it still spells each
chord via its own `CadenceState.stateSpelling` (which is
`inferSpelling`-derived from just that chord's pitches). The grid and
diagnostic may occasionally disagree on a chord's accidentals when the
chord's own inference differs from the bar's modal inference — both
are musically valid under their respective contexts.

**Mode classification** (triad-anchored, history-aware):

1. Pick the partner strata for bar `i`: the most recent strata in the
   bar history with `s ≠ s_curr`; if none (run started here, or every
   prior bar shared the strata), the first later bar whose strata
   differs; failing that (a single-strata run), the positional partner
   inside the bar's tristrata.
2. Union the current strata's chroma with the partner's chroma → 7-PC
   diatonic set (guaranteed by the framework when both strata sit in
   the same tristrata, which the walk ensures).
3. Classify the union exhaustively against the 28-mode taxonomy
   (`classifyModeAt`), pinning the root to the triad's harmonic root
   PC. This always succeeds for walk-legal input: every 7-PC union of
   two strata is a transposition of the major, the harmonic minor or
   the harmonic major scale (of the 55 pairs of strata 32 make seven
   notes: 12 major, 10 harmonic minor, 10 harmonic major, and no melodic
   minor) and classifies at all seven of its tones (verified
   exhaustively), and the triad root is always in the union.
4. Annotate the parent key by inverting `modeDegree` over the matched
   `ModeQuality` to recover the parent root and family.

No walk produces a union of other than 7 PCs: every step is one
`allowedNext` allows, `absStrata` and `relStrata` only narrow that pool,
and a lock that leaves the seeding strata out does not start. The
diagnostic keeps a line for a bar built otherwise, `mode  invalid
overlap   {<overlap PCs>}` with no parent-key tag.

**Strata-containment guarantee.** Under `pcStrictContainment`, both
fallback and graph candidates are filtered against every absolute PC of
the candidate triad — including the bass — so an inverted chord cannot
leave the strata by its bass note. The flag is set only inside
`runStrataGen` and `runStrataGenFrom`; `gen` exempts the bass from the
overtone check, which is what lets `hcRoots "fall<…>"` pass through
chromatic tones.

Deferred follow-ups:

* **`gen` self-derivation.** SHIPPED 2026-08-29 — `gen` (and `genJ`)
  derive S and M layers from their own triad sequences via chordscale
  key-area analysis ([CHORDSCALE.md](CHORDSCALE.md)). The shipped design
  is deliberately chord-scale rather than strata-based: the derived S
  layer is an anhemitonic pentatonic (the `MajorPenta` family below) and
  the M layer the detected key's mode per bar, not members of the
  octatripentatonic strata tables.
