# theHarmonicAlgorithm — Architecture Guide

How the system is put together: the generative pipeline, the layering
that keeps it honest, and the data structures everything else is built
on. For usage, see [README.md](../README.md) and
[USER_GUIDE.md](../USER_GUIDE.md); for the harmonic theory behind the
newer subsystems, [OCTATRIPENTATONICS.md](OCTATRIPENTATONICS.md) and
[ALGORITHMIC_ORCHESTRATION.md](ALGORITHMIC_ORCHESTRATION.md).

---

## 1. Overview

theHarmonicAlgorithm generates harmonic progressions from transitions
learned across over 10,000 compositions by over 1,000 classical and jazz
composers (the Yale Classical Archives Corpus, YCACL, and the
Jazz-Chord-Progressions-Corpus), and plays them through TidalCycles. Generation:

1. Cadence transitions are stored in Neo4j as a weighted graph.
2. Harmonic constraints define what is *valid* (overtones, key, roots,
   pedal tones, drift, inversion spacing).
3. Candidates are scored — corpus weight and dissonance per step;
   voice-leading cost at progression scoring and arrangement.
4. The next chord is sampled probabilistically, entropy controlling how
   far down the ranking the sampler will reach.
5. The result is arranged into TidalCycles patterns (this is where
   cyclic-DP voicing runs).

```
                 R→E→T GENERATION PIPELINE

  Input state (root, intervals, spelling)
            │
            ▼
  ┌───────────────────────────────────────────┐
  │ R: RULES — define the valid space         │
  │   overtone · key · roots · pedal ·        │
  │   drift · inversion spacing · strata      │
  └───────────────────┬───────────────────────┘
                      ▼
  ┌───────────────────────────────────────────┐
  │ E: EVALUATION — score the valid           │
  │   graph weight · dissonance               │
  └───────────────────┬───────────────────────┘
                      ▼
  ┌───────────────────────────────────────────┐
  │ T: TRAVERSAL — choose                     │
  │   gamma sampling (entropy)                │
  └───────────────────┬───────────────────────┘
                      ▼
  Output state (next chord) → appended, then repeat
```

### The three principles

1. **The Harmonic Algorithm** — the generative engine described here:
   an R→E→T pipeline whose ancestry runs from an exhaustive
   combinatorial mapping of overtone triads (2016), through a diagnosis
   under Wiggins' Creative Systems Framework (Wiggins 2006; the
   diagnosis made in the 2018 paper), to a Markov walk over a Neo4j
   graph with gamma-distribution sampling (V3).
2. **Algorithmic Orchestration** — scoring for a virtual orchestra
   through TidalCycles, with musical elements abstracted into harmony,
   form and instrument interfaces. See
   [ALGORITHMIC_ORCHESTRATION.md](ALGORITHMIC_ORCHESTRATION.md).
3. **The Spectral Narrative** — macro-level compositional arc as data:
   form nodes carrying kinetics, dynamics and progression, placed in
   wall-clock seconds or bars, with smooth or snap transitions
   (Section 6).

---

## 2. The Creative Systems Framework (R→E→T)

The architecture implements Wiggins' framework, which models creative
generation as three separable components:

| Component | Question | In this system |
|---|---|---|
| **Rules (R)** | What is *valid*? | Constraint filters over pitch-class sets, chord structures and root motion |
| **Evaluation (E)** | Which valid things are *good*? | Corpus edge weights and Hindemith dissonance per step; voice-leading cost at the whole-progression level (`attempt`) and in the Arranger |
| **Traversal (T)** | Which one do we *take*? | The per-step graph walk, sampled by a gamma distribution under an entropy parameter |

The separation is the point. Mixing constraint and preference makes a
system brittle; keeping them apart means the same R can be traversed
differently (change entropy, change nothing else), and a new E can be
dropped in without touching what counts as valid.

### What the pipeline order actually is

In Wiggins' formalism R, E and T are three *rule sets*, and the
generator consumes all three at once — no stage ordering is implied by
the framework. "R→E→T" here is the *reading order of the simplest
step*: for plain `gen` with overtone/key/roots filters, one step of
`stepChainBody` (`Framework/Builder/Core.hs`) literally filters, then
scores, then samples. The full system deviates from that order in four
designed ways, and it is more useful to know them than to pretend the
arrow is an invariant:

1. **Soft constraints filter after scoring.** `drift`, `invSkip` and
   pedal preference run over the *scored* pool (`Core.hs` step body),
   so their path is R→E→R→T — and all three relax to the unfiltered
   pool rather than emptying it, making them advisory rather than hard
   R (the overtone/key/roots core is hard).
2. **The fallback fuses E and T.** The 660-candidate constructive
   fallback's score includes a small gamma perturbation
   (`computeFallbackScore`), deliberately breaking score ties
   so the pool needs no size cap. A little T lives inside that E.
3. **`genP` runs T first.** The strata walk is drawn for the whole
   progression up front, each step weighted by the walk's three leans
   (`sameBoost`, `flipBoost`, `triBoost`), and then *defines* per-bar
   R — T→R→E→T. (`OCTATRIPENTATONICS.md` describes the per-bar layer;
   this is the step before it.)
4. **`attempt N K` runs E after T.** Whole progressions are generated,
   then scored by a second, differently-weighted evaluation
   (`Evaluation/Scoring/Progression.hs` — the only place voice-leading
   cost enters evaluation) and the best is kept: (R→E→T)ⁿ → E.
   For the single-progression families that evaluation weights cadence
   favourability at 0.5 and root motion and voice leading at 0.25 each;
   mode validity carries no weight and acts only as a gate. Offline
   (`seek "none"`) the cadence term drops out and the other two take 0.5
   each, and `genJ` reads cadence favourability from the `:Change` graph.
   Root motion is measured between harmonic roots (between basses for
   `genJ`, whose graph keys a change on its bass), so an inversion is
   scored on the chord it is. Voice leading is the mean over the edges of
   the cost of the smoothest close-position connection between two bars:
   both are folded into one octave, the break tried at each of the twelve
   pitch classes, and the cost is `voiceLeadingCost`'s, the semitones
   moved with its penalties for parallels and leaps and its credits for
   contrary and stepwise motion. It does not depend on the key a
   progression is in. An edge costing 1.0 scores full marks and one
   costing 4.5 none, the range measured across the families. The closing
   edge, last bar back to first, is scored as the motion it is, and voice
   leading skips an edge into or out of an empty bar.
   An attempt is viable when it passes the gate and its total clears
   `viability` (0.5 unless set); the loop stops at N viable attempts or
   after K, and keeps the best total, viable or not. Under an active
   `rise`/`fall` the attempt that kept the direction on most of its own
   steps wins before the total is consulted. A K of 1 bypasses the loop,
   and the scoreboard prints only at `''` verbosity with K above 1. An
   online run of `gen`, `genE` or `genP` opens the graph once: the K
   walks and the scorer share one source that remembers every node it
   has fetched, resolved under the blend. `genJ` opens the graph for each
   attempt and scores through a cache of the `:Change` graph; its seek
   names are resolved once for the run.

None of these breaks the framework — they are what "T consults R and E"
looks like in a real system. What the separation guarantees is not a
fixed stage order but that each rule set can be changed without
rewriting the others.

### Aberration, and why this generator cannot do it

Wiggins requires E to be *independent* of R: if taste can only approve
what the rules already permit, no rule-breaking output can ever be
valued, and the rules can never legitimately change. Output that
violates R is **aberration**; aberration that E values anyway is
*productive*, and it is the one mechanism by which R gets rewritten.

In this codebase R is enforced as a pre-scoring filter over both
candidate sources, so the generator structurally cannot aberrate — it
will never offer a chord outside its own rules. The aberration channel
is human: `lead` (`Interface/Tidal/Arranger.hs`) takes no
`HarmonicContext` and validates nothing, so a hand-typed chord enters
the progression regardless of the active rules; `genFrom`, splicing and
`genGrid` likewise move material without re-validation. Every widening
of R in this project's history has come through that channel. One
narrow, deliberate exception exists inside the generator itself: with
`rise`/`fall` active, the targeted bass pitch class is exempted from
the overtone check (`Core.hs`, `matchesContextWithTarget`) to allow
chromatic passing bass notes — a designed crack in R, kept small on
purpose. A second belongs to `genJ` alone. It has no constructive
fallback, so when its rules leave no chord at a step it gives them up
for that step, by stages. Under `rise`/`fall` the size of the step goes
first, then the key's hold on the tones above an allowed root, then the
direction; last, with a direction or without, the whole tonal filter.
The `genJ'` trace names each stage (`genJ: … relaxed for this step`);
`genJ` alone prints nothing of it. The classical walks never leave
their rules: under `rise`/`fall` what gives way is the direction, with
the tonal filter kept, and a pool the rules empty is never filled from
outside them.

The channel stays open but is no longer silent: when a Fresh, grid,
genE, genJ or genP generation's starting state escapes the active context, a one-line
non-fatal notice is printed at emission time
(`cueEscape`, `Builder.hs`) — `⚠ cue escapes R: contains F#
A# C# outside the key/overtone set` — once per invocation, including
under `attempt`. A bar 1 drawn for an uncued `gen`, `genE` or grid takes
its root from the roots filter, so that root alone is not reported. The cue is honoured regardless; the notice makes the
aberration visible at the moment it happens. Relatedly, the diagnostic
trace's *Candidates* line lists only chords present in the final
sampled pool — a chord excluded by R or by an advisory filter at that
step is never displayed as if it had been available.

The `gen'` and `gen''` traces open with a `Mode:` line:
`Mode: online (composers: all)` under `"*"`, the parsed composer names
under a blend, and `Mode: offline (fallback only …)` under `"none"`. The
verbose trace then prints, for each step, the graph and fallback pool
sizes, the six best candidates of the pool the choice came from (with
their graph confidence, or their fallback score and its chord, motion and
gamma components), the chosen index over the pool size, and the root
arithmetic of the advance.

| Layer | Modules | Responsibility |
|---|---|---|
| Rules (R) | `Rules/Types/`, `Rules/Constraints/`, `Rules/Import/` | Valid pitch-class sets, chord structures, filter parsing, corpus ingestion |
| Evaluation (E) | `Evaluation/Scoring/`, `Evaluation/Database/`, `Evaluation/Analysis/` | Dissonance, voice-leading cost, graph queries with composer weights |
| Traversal (T) | `Traversal/` | Gamma sampling; walking-bass line synthesis |
| Orchestration | `Framework/Builder*` | Runs the R→E→T loop, threads state, emits diagnostics |
| Interface | `Interface/Tidal/` | TidalCycles bridge, voicings, form, instruments |

---

## 3. Four-Layer Architecture

The codebase is organised into four vertical layers — Memory → Brain →
Hands → Voice — with dependencies flowing strictly downward.

```
┌──────────────────────────────────────────────┐
│ Layer D: VOICE — TidalCycles interface       │
│   pattern bridge · voicings · form/kinetics  │
│   groove · walking lines · orchestra         │
└──────────────────┬───────────────────────────┘
                   │ depends on
┌──────────────────▼───────────────────────────┐
│ Layer C: HANDS — evaluation & traversal      │
│   graph queries · dissonance · voice leading │
│   Markov analysis · probabilistic selection  │
└──────────────────┬───────────────────────────┘
                   │ depends on
┌──────────────────▼───────────────────────────┐
│ Layer B: BRAIN — music theory types          │
│   ℤ₁₂ pitch algebra · harmony naming ·       │
│   progressions · scales/strata vocabulary    │
└──────────────────┬───────────────────────────┘
                   │ depends on
┌──────────────────▼───────────────────────────┐
│ Layer A: MEMORY — rules & corpus ingestion   │
│   CSV parsing · transformation · graph write │
│   constraint specification · overtone sets   │
└──────────────────────────────────────────────┘
```

**Boundary rule**: B imports nothing from C or D; C may import from B
but not D; D may import from B and C. This is what keeps the music
theory reusable independently of both the database and TidalCycles.

Two things in the code stand outside that reading. Ingestion
(`Rules/Import/`) is a side branch and not a floor: it runs once, and it
reads the dissonance scorer and the Markov counts in `Evaluation/` to
compute what it stores. And the jazz namer sits in the same directory
(`Rules/Import/Jazz.hs`) and is read from every layer, the types
included.

**Layer A — Memory** (`Rules/Import/`, `Rules/Constraints/`). Ingests
the corpus and defines the valid space. The ingestion path is
`CSV → ChordSlice → Cadence → Neo4j NEXT edges`, run once via
`stack run`.

**Layer B — Brain** (`Rules/Types/`). Foundational algebra. Types
enforce invariants: `PitchClass` is a newtype over ℤ₁₂ whose `mkPitchClass`,
literals and arithmetic all reduce mod 12 (the raw `P` constructor is exported
for pattern matching and does not).

**Layer C — Hands** (`Evaluation/`, `Traversal/`, `Framework/`). Scores
and chooses. Entropy controls exploration: low values exploit the
top-weighted transitions, high values reach further down the ranking.

**Layer D — Voice** (`Interface/Tidal/`). Turns progressions into
patterns. Key mechanism: **modulo wrap** — progressions are finite,
TidalCycles patterns are infinite, so `degreeLookup` wraps the 1-indexed
chord selection (`(i - 1) mod n`), letting any pattern run over any
progression indefinitely. A rest in the selection selects no chord, and
nothing that follows the chords is struck in it: `arrange` and
`arrange'`, the written lines of score mode, `composite`, the walking
bass, the continuo and `subKick`. A note written longer than its bar
keeps its length; what a line holds of itself (the sub's held note)
ends at the rest, and nothing is prepared across a rest or led into one:
the continuo suspends and approaches only between chords that touch, and
the walking bass closes on the chord it has and enters afresh after.
`warp` also reads `%` as the step before it again, whole, as a chart
writes it, and the printed grid writes a bar that repeats the one before
as `%`.

---

## 4. Module Structure

**Toolchain.** Stackage **lts-24.56** / **GHC 9.10.3**, language edition
GHC2021 with a project-wide `OverloadedStrings` default, building against
**TidalCycles 1.10.3** and **Neo4j 5.26** over the HTTP Query API.
`stack.yaml` sets `system-ghc: true`, so the compiler on PATH is the one
used. The library compiles warning-clean under `-Wall`.


```
src/Harmonic/
│
├── Lib.hs                      [public API re-export]
├── Config.hs                   [Neo4j connection + corpus paths]
├── Database.hs                 [HTTP Query API transport]
│
├── Framework/                  [R→E→T orchestration]
│   ├── Builder.hs              [facade; gen/genE/genP/genJ/genFrom families]
│   └── Builder/
│       ├── Types.hs            [HarmonicContext, GenConfig, diagnostics types]
│       ├── Core.hs             [chain building, candidate pools, filtering]
│       ├── Modifiers.hs        [the modifier chain: cue/len/seek/entropy/…]
│       ├── Strata.hs           [strata-walk placement + adjacency]
│       ├── StrataGen.hs        [the genP runner]
│       ├── JazzGen.hs          [the genJ runner]
│       ├── PolyGen.hs          [the genE runner (polytonal partner pass)]
│       ├── Diagnostics.hs      [diagnostic rendering]
│       └── Portmanteau.hs      [composer-name blending]
│
├── Rules/                      [R component + Layer A/B]
│   ├── Types/
│   │   ├── Pitch.hs            [ℤ₁₂ pitch-class algebra]
│   │   ├── Harmony.hs          [chord/cadence types and naming]
│   │   ├── Progression.hs      [progression monoid]
│   │   ├── Scale.hs            [modes, pentatonics, strata/tristrata vocabulary]
│   │   └── ProgressionContext.hs [the three bar-aligned layers + provenance]
│   ├── Constraints/
│   │   ├── Filter.hs           [filter-string parsing; overtone/key/root sets]
│   │   └── Overtone.hs         [triad generation from overtone sets]
│   └── Import/
│       ├── CSV.hs              [YCACL CSV parsing]
│       ├── Transform.hs        [ChordSlice → Cadence]
│       ├── Types.hs            [import data types]
│       ├── Jazz.hs             [jazz chord-symbol parser + bass vocabulary]
│       ├── Merge.hs            [transition-count merging]
│       └── Graph.hs            [Neo4j schema writes]
│
├── Evaluation/                 [E component]
│   ├── Scoring/
│   │   ├── Dissonance.hs       [Hindemith interval vectors]
│   │   ├── VoiceLeading.hs     [voice-leading cost, cyclic DP solvers]
│   │   └── Progression.hs      [whole-progression scoring for rank-and-select]
│   ├── Database/Query.hs       [Neo4j queries with composer weights]
│   └── Analysis/
│       ├── Markov.hs           [transition probability computation]
│       └── KeyArea.hs          [key-area Viterbi; chordscale S/M derivation]
│
├── Traversal/                  [T component]
│   ├── Probabilistic.hs        [gamma-distribution sampling]
│   └── WalkingBass.hs          [walking-line note choice: strong beats, passing tones]
│
└── Interface/Tidal/            [Layer D]
    ├── Bridge.hs               [pattern lookup, arrange/arrange', warp/rep]
    ├── Arranger.hs             [voicing strategies + progression combinators]
    ├── Form.hs                 [kinetics framework: nodes, gating, IK context]
    ├── Groove.hs               [subKick, subKick', fund]
    ├── LineHarmony.hs          [walking bass as a Tidal interface]
    ├── Orchestra.hs            [instruments, voices, divisi, sections]
    ├── Score.hs                [score mode: bar blocks, degree lines, dynamic marks]
    ├── Ornament.hs             [baroque ornament signs over a degree line]
    ├── Continuo.hs             [continuo realisation from the selected chords]
    ├── Info.hs                 [performer's panel and editor cues]
    ├── OctatripentatonicT.hs   [strata provenance reporting helpers]
    ├── PolytonalT.hs           [polytonal layer-view reporting (genEReport)]
    ├── ChordscaleT.hs          [chordscale key/mode/pentatonic report]
    ├── Recall.hs               [save / recall: progressions as chart text]
    ├── Instruments.hs          [MIDI channel routing helpers]
    ├── Motif.hs                [motivic development: >:<, mirror, retro]
    ├── Display.hs              [12 Step LED feed: bar/seconds CC arithmetic]
    ├── Devices/S1.hs           [Roland AIRA S-1 CC map]
    ├── Devices/P6.hs           [Roland AIRA P-6 CC and pad map]
    ├── Devices/JV1010.hs       [JV-1010 drum map, continuo bank addressing]
    ├── Devices/NanoSynth.hs    [NanoSynth rig, GM kit, continuo addressing]
    ├── Devices/Symphonic.hs    [sampled-orchestra rig, one voice per track]
    ├── Devices/MPCStudio.hs    [MPC Studio pads as a harmony-following pitch matrix]
    ├── Devices/RC10R.hs        [Boss RC-10R looper structural controls]
    └── Utils.hs                [pattern/time utilities]
```

`Utils` holds the pattern helpers a launcher reaches for: `swing8` and
`swing16` (swing by proportion, 0.5 straight), `humanise` (velocity
jitter, added with `|+`), `oct`, `pullBy` and `pushBy`, `binaryrange lo hi`
(a boolean gate whose density wanders between two step counts), `over` or
`-->` (a list stepped through by a 0 to 1 control), and the note-length
constants `hemidemisemiquaver` to `minim` (1/64 to 1/2 of a cycle).
`voiceRange (lo, hi)` in `Bridge` drops the degrees of a pattern that fall
outside the range; it does not fold them in.

One subsystem has its own document and is only sketched here:

- **Octatripentatonics** (`Scale`, `ProgressionContext`, `Strata`,
  `OctatripentatonicT`) — harmony carried in three densities at once,
  walked through a curated space of interlocking pentatonic sets.
  See [OCTATRIPENTATONICS.md](OCTATRIPENTATONICS.md).

### Walking bass (`WalkingBass`, `LineHarmony`)

Linearises harmony into a quarter-note bass line, adapted from Gary
Willis's *Fingerboard Harmony for Bass*.
`walkLine` is a pure function of `(voiceFn, progression)` in three
passes. `lineHarmony` adds one input to it (`walkLineDyn`): the level of
each bar, read from the launcher's scalar and the form's dynamics when
the line is built, which steers the register of the beat-1 arc. A
dynamic driven by a live controller reads as its default then and leaves
the walk as it is.

1. **Beat 1s** — the notated root (or `fund`) of every bar, placed by a
   greedy nearest-to-previous chain with a soft direction-persistence
   bias, a half-weight loop-closure pull on the final bar, and a
   root–fifth alternation option inside runs of repeated chords. Bar 0
   anchors at the register centre.
2. **Beat 3s** — the chord tone (or, at a surcharge, a key-area palette
   tone) minimising smoothness plus a consonance
   table (P5 ≺ root ≺ 3rds ≺ 7ths ≺ colour tones), so strong beats stay
   grounded anchors.
3. **Beats 2/4** — weighted connectors from the local scale (the chord
   tones of the previous, current and next bars, plus chromatic neighbours
   of the target; the key-area palette, 'Analysis.KeyArea.barPalettes',
   per-bar mode sets from the same whole-progression analysis that derives
   the chordscale S/M layers, enters only as the minor-thirds bonus set): sandwich motion preferred,
   leading tones and root/P5 approaches rewarded on beat 4, copy and
   repeat gates. Progression-level consonance (`progConsonance`) scales
   strictness; derived entropy (`progressionEntropy`) drives the repeat
   probability.

`walkLineP` is the octatripentatonic variant: the connector pool becomes
the bar's strata ∪ mode ∪ neighbour-triad overlap (closed — no chromatic
outsiders) with three-tier preference.

`walkLineJ` is the jazz variant, and the reason it exists is that a
corpus chord symbol describes a working voicing rather than a bass
player's reading of it: 13th chords carry no 5th and no 11th, altered
qualities put a #5 or b5 where the 5th would be, and notated colours
(b9, #9, #11, b13) are tension to pass through, not tones to land on.
`Rules.Import.Jazz.bassVocabFor` derives that reading per bar — the
triadic **target** tones a line aims at, the defining seventh, the
favourable passing extensions, the avoid tones, and *the* fifth
(restored where the symbol implies one the voicing omits). The vocabulary
then corrects every fifth-driven term, tiers the beat-3 pool (target ≺
seventh ≺ passing ≺ palette) and the beat-2 preference, and keeps avoid
tones off strong beats while leaving them reachable as weak-beat colour.
The vocabulary is read from the chord's root, and the root is the
namer's. Where its reading of the whole set counts the bass as a chord
tone, the root is that reading's: C7 over E is a C chord, and the line
aims at C, E and G over an E bass; D over C is D7 on its seventh. Where
it does not, the bass is the root: F over G reads as a G chord. The key
detector reads the same root, so C13 voiced without its fifth is heard
as C Mixolydian.
The same triad/extension logic feeds key detection, which since the
chordscale unification is `Analysis.KeyArea`: a cyclic Viterbi over 24
key areas (12 major + 12 composite minor — one tonic realised per bar as
its natural / harmonic / melodic form) with probe-calibrated switch
penalties and boundary bonuses at dominant-approach and tonic-arrival.
Extensions still sharpen the reading — an altered dominant votes a minor
tonic, a #11 over a major seventh rules out the subdominant — but as
emission evidence inside a whole-progression optimisation rather than a
per-bar vote window. One detector feeds both the walk's palettes and the
chordscale layers (full theory: [CHORDSCALE.md](CHORDSCALE.md)); under a
reordering chord selection the walk re-analyses the performed sequence,
deliberately. A declared M layer, one the analysis would not derive from
the context's chords, is used as it stands.

`LineHarmony` selects the variant per context — strata chroma for
`FStrata`, bass vocabulary for `FJazz`, plain tone sets otherwise — with
the chosen side-channel folded into the cache key so lines never collide.
It wraps whichever variant in the cached Tidal interface and resolves the
**performed** bar sequence from
the chord-selection pattern, so warped/repeated bars are walked in the
order the audience hears them (non-periodic selections fall back to
stored order). The line is made when it is built, from the selection as
it then stands, so it does not follow a selection driven by a live
controller; nor does the continuo, for the same reason. `arrange`,
`composite` and score lines read the selection as they play and do
follow one. The register is a 21-semitone window (MIDI 28–48); its
absolute octave at the speaker depends on the synth patch via
`tidalNoteOffset`.

The pattern list is a kinetics ladder: N patterns divide the kinetics
range into N equal windows and only the pattern whose window holds the
current value plays (`kinPick`), so a leading `"~"` silences the low half
of a two-pattern list. The dynamics argument is applied once inside
`lineHarmony`, and a launcher must not multiply by it again. The dynamics
also shape the line: per-bar levels, centred on the walked period's mean,
bias beat 1 upward on quieter bars and downward on louder ones, and a bar
that falls 0.25 or more below the one before resets beat 1 to its lowest
register. Only dynamics known at evaluation time count (the argument and
the form's node dynamics); live control signals leave the walk neutral.

---

## 5. Core Concepts

### 5.1 The zero-form invariant

All cadences are stored as **relative** intervals starting at
pitch-class 0.

```
ABSOLUTE (Chord)                RELATIVE (Cadence)
Root + intervals                Movement + zero-form intervals

C major:  C + [0,4,7]           up 0  + [P 0, P 4, P 7]
F major:  F + [0,4,7]           up 5  + [P 0, P 4, P 7]
G major:  G + [0,4,7]           up 2  + [P 0, P 4, P 7]
                                        ↑ same structure
```

Why: analysis becomes transposition-invariant, the corpus stops being
biased toward frequently-written keys, the state space shrinks by a
factor of twelve, and what gets learned is harmonic *movement* rather
than chord identity.

Enforced at Neo4j query results, at `toCadence` conversion, and in
fallback generation. Concrete pitch classes are recovered at runtime by
adding the current root.

### 5.2 State threading

Generation threads a `CadenceState` (`Rules/Types/Harmony.hs`):

```haskell
data CadenceState = CadenceState
  { stateCadence     :: Cadence             -- function, movement, zero-form intervals
  , stateCadenceRoot :: NoteName            -- the bass: the pitch the intervals stand on
  , stateSpelling    :: EnharmonicSpelling  -- flat or sharp
  }
```

The relative cadence carries the learned structure; the absolute bass
and spelling carry what the listener actually hears and what the
diagnostics print.

Two pitches describe a bar, and they differ on an inversion. The bass
(`stateCadenceRoot`, read by `root`) is the lowest tone, the one the
zero-form intervals are counted from. The harmonic root is the tone the
chord is built on: for the six inverted triad shapes it lies above the
bass by `inversionOffset` (E G C has C a minor sixth above its bass),
and for every other triad it is the bass. Two functions read it, and on
a chord of four tones or more they answer different questions. `fund`,
which a sub or a bass line plays, asks the jazz namer what the chord is:
C7 over E is C, and C13 voiced without its fifth is C. `frameRoot`,
which the walk and the scorer measure movement from, reads the triad the
walk keys the chord by in the graph, because the graph's next movement
is counted from that triad's root: the same C13 is keyed as A minor over
C, and its root there is A. On triads the two agree.
The classical graph's movement is root to root, the jazz graph's bass to
bass, and a progression context says which it holds (`movementFrame`).
A walk therefore places the next chord's root by the movement and then
its bass below that root: C major followed by `( pedal -> maj_1stInv )`
is E G C, the same harmony with its third in the bass. Splices,
regeneration cues and the scorer read movement in the same frame.

When no `cue` is given, the first state is drawn to fit the request.
`gen` and `genE` draw a root-position triad inside the tonal context that
holds any required pedal tone, so an uncued walk under `hcKey "3b"` opens
in three flats; with every filter wild the random default cue stands.
`genP` draws from inside its seeding stratum, and `genJ` from the jazz
graph's departure nodes, weighted by their outgoing confidence, preferring
nodes inside the context and never a slash structure. Under `attempt` the
cue is drawn once, so every attempt starts from the same chord.

A progression can also be built by hand: `fromCadenceStates
[initCadenceState 0 "C" [0,4,7], initCadenceState 5 "F" [0,4,7]]` gives
each state its approach movement in semitones, its root and its
intervals. `initCadenceState` reduces anything larger than a triad to a
triad; `mkCadenceStatePCs` keeps every tone. `lead` reads
`"<root> <quality> (<movement>)"`, every part optional and a missing part
drawn at random. `lead'` takes note names: the first is the root and
bass, the rest become intervals of any number, an accidental typed on the
root sets the spelling, and an optional `(N)` fixes the movement as in
`lead`.

`genFrom s a b` regenerates bars a to b of `s` (counted from 1, wrapping
past the end) from a cue inferred from the bar before a, which a `cue` in
the chain overrides. The family of `s` chooses the path (strata, jazz,
polytonal or triad), the new bars are spliced back, the approach
movement of the next kept bar is recomputed across the seam, and the
printed grid is the whole spliced progression. Its standard and verbose forms, `genFrom'` and `genFrom''`,
add a `regenerated bars` note and number the trace rows by source bar.

### 5.3 Progressions and the three layers

A `Progression` is a `Seq CadenceState` with a `Monoid` instance. The
richer `ProgressionContext` (`Rules/Types/ProgressionContext.hs`) carries
three bar-aligned layers plus optional provenance:

```haskell
data Layer = T | S | M | TS | TM | SM | TSM | PT

data ProgressionContext = ProgressionContext
  { triadLayer   :: Progression
  , strataLayer  :: Progression
  , modeLayer    :: Progression
  , pcProvenance :: Maybe (Seq (Tristrata, StrataLabel))
  , pcFamily     :: Family
  }
```

`arrange` takes the layer as an argument, so the same pattern can read
any view of one generated result. `T`/`S`/`M` project the stored
layers; `TS`/`TM`/`SM`/`TSM` synthesize pointwise pitch-class unions
per bar, rooted on the lowest constituent layer (T before S before M —
the foundation owns a merged bass); `PT` synthesizes the pivot tones
every layer shares. The strata-first `genP` family populates the layers
with curated strata/mode chromas; the polytonal `genE` family (below)
fills them with independent partner triad chains; `gen` and `genJ`
derive theirs by chordscale key-area analysis — S the bar's best-fit
anhemitonic pentatonic, M the detected key as the mode on the bar's
root ([CHORDSCALE.md](CHORDSCALE.md)). Only raw hand-built contexts
(`fromChords`/`fromProgression` without `chordscale`) still duplicate
the triad across all three layers.

`save` (`Interface/Tidal/Recall.hs`) prints a context as a
`name = recall …` chart to paste back, one bar per line. A chart writes
what cannot be worked out. A bar is its notes, root first, and `%` is the
bar before again; a name, a movement or a spelling follows the notes only
where the stored one is not the one they give (the name the notes take,
the motion from the bar before, the spelling they show). The scale layers
are left to `chordscale` for a `gen` or `genJ` progression and to the
walk for a strata one, whose bars end with their place in it
(`"A C# E | II-VI-X VI"`); where a context holds other layers the bar is
written `T | S | M`, with `=` for a layer that is the bar's chord. `save`
reads its text back and keeps the shortest form that returns the
identical context, so the format is lossless for every family. `recall`
is pure, and a chart is written by hand in the same terms:
`recall "triad" ["C E G", "%", "F A C", "G B D"]`.

### 5.3a The genE family (polytonal generation)

A distinct generator family (`genE`/`genE'`/`genE''`, family-aware
`genFrom`, `Harmonic.Framework.Builder.PolyGen`, family tag `FPoly`).
Full theory and the viability study behind the design:
`documents/POLYTONAL.md` (the viability study it summarises is in the author's unpublished archive).

The **foundation walk** (T layer) is byte-identical to `gen` — the same
chain builder, and the only place R constraints (key, roots, rise/fall
direction, drift, pedal, inversion spacing) apply: the foundation owns
the bass. The **partner pass** then walks two partner triad chains over
the finished foundation. Each partner bar continues from its OWN
previous bar's transition list (every partner bar is a real graph edge
of its own layer's history), filtered to the overlap rules against that
bar's foundation triad: share exactly 2 pitch classes with it, union of
all three exactly 5. Those rules admit two per-bar geometries — the
traversal chooses freely between them: **common-dyad** (all three
triads share one dyad; every layer pair sounds 4 tones) and
**base-anchored** (partners take different foundation dyads; T-pairs
sound 4 tones, S+M the pentad). Partners honour the harmonic space
(key / allowed roots / overtones, via the same R predicate with no bass
target) but never the direction specs or strata machinery.

Jointly valid (S, M) pairs are ranked by summed own-list rank and drawn
with one entropy-scaled gamma over the pair pool; supply relaxes from
the corpus lists through a space-constrained pure enumeration over all
220 absolute 3-PC sets to an unconstrained enumeration floor, so
partner selection is total — under a crushing context the foundation
degrades exactly as `gen` does (absorbing repetition), never the
partners. S/M identity is assigned once at the end (lower whole-layer
dissonance total = S); a partial regen (`genFrom`) preserves the
source's labelling and seeds the partner chains from the kept bars.

The corpus graph is 3-set only; the **shadow projection**
(`walkTriadCadence` — every state projected to its most-consonant
rooted embedded triad for graph fetch keys, R filters, and drift
comparisons; identity for all ≤3-interval states) remains for the
places >3-note material still enters a walk: regen cues over hand-built
`lead'` progressions, and the genJ classical steer. Corpus-shaped
means `corpusFunctionality`'s 55-form table (Harmony.hs), transcribed
from the live graph: the database was ingested under legacy naming
(e.g. `[0,3,8]` → `maj_1stInv`), which the modernised zero-form namers
deliberately diverge from, so fetch keys cannot be derived from them.
The same table fixed a latent bug in `gen` itself: `constructCadence`
previously read inversions back under modern names, so every
graph-selected inversion silently dropped the walk to fallback for one
step.

Attempt scoring reads the triad layer for the three single-progression
families, and `cadenceFavFromMap` projects any >3-note bar through the same
shadow before keying the corpus map; voice-leading scoring reads each
triad-layer bar at full cardinality (sorted absolute pitch classes, §7).

genE ranks differently, because it *is* three progressions: each layer is
scored in its own right and blended (0.5 foundation, 0.25 each partner),
and a divergence axis measures how far the layers stand apart — partner
geometry and root spread, averaged over bars. Divergence is the purpose of
the family, so it carries real weight rather than breaking ties; the
calibration, and the requirement that raising K raise both means, are
recorded on `polyDivergenceWeight`.

### 5.4 HarmonicContext

The constraint record (`Framework/Builder/Types.hs`) — the R component,
built by composing modifier functions over the chromatic default
`hContext`:

```haskell
data HarmonicContext = HarmonicContext
  { _hcOvertones        :: Text   -- pitch palette ("*" = all)
  , _hcKey              :: Text   -- key signature
  , _hcRoots            :: Text   -- allowed bass notes
  , _hcDrift            :: Drift  -- consonant / dissonant / none
  , _hcInversionSpacing :: Int    -- min non-inversions between inversions
  , _hcPedal            :: Text   -- required/preferred tones ("C G?")
  , _hcTristrata        :: Text   -- tristrata allow-list ("" = all twelve)
  }
```

```haskell
ctx = invSkip 2 $ consonant $ hcPedal "C?" $ hcKey "0#" $ hcOvertones "E A D G" $ hContext
```

The overtone, key and roots strings support the wildcard `*`, subtraction (`-Bb'`),
prime notation for exact pitches (`E'`), and — for roots — forced
stepwise motion (`rise`/`fall`, with `<…>` step lists; whitespace before
the bracket is tolerated). All three contexts share one parser core, so
the grammar cannot diverge between them. The roots string additionally
accepts the magic values `key` (mirror the key filter) and `tones` (the
key-filtered overtone set). A token no branch recognises is ignored for
generation but named in a `⚠` warning printed once per generation — a
typo never silently reshapes the rule set. Overtone strings expand each
named fundamental to its playable set (root, fifth, third).

When the overtone string names its strings (`"E A D G"`), the `gen'`
trace annotates each chord tone with the strings that sound it:
`B: E2/G3` reads as overtone 2 of the E string or overtone 3 of the G
string (1 the fundamental, 2 the fifth, 3 the third). `/` separates
alternative strings, and `+` joins overtone numbers listed under one
string name.

---

## 6. Database Schema

**Connection**: HTTP Query API at `http://localhost:7474` (`POST /db/neo4j/query/v2`), credentials `neo4j/password`
(local development defaults, see `Config.hs` and `docker-compose.yml`).

**Node** — one per distinct zero-form cadence, uniquely keyed by its
`show` representation:

```cypher
(:Cadence {
  show:       String,   -- canonical rendering; UNIQUE constraint
  movement:   String,   -- root movement class
  chord:      String,   -- chord rendering
  dissonance: Integer   -- precomputed Hindemith score
})
```

**Relationship** — one per observed transition, carrying a per-composer
weight map:

```cypher
(:Cadence)-[:NEXT { confidence: Float, weights: String }]->(:Cadence)  -- weights: JSON object, composer → weight (sparse); confidence: their sum
```

Queries match `(c:Cadence {show: $show})-[r:NEXT]->(n:Cadence)` and
resolve `r.weights` against the caller's composer blend — `"*"` reads the
pre-summed `r.confidence` instead, a name selects one, `"bach:30 debussy:70"` mixes with
those coefficients.

**Corpus**: Yale Classical Archives Corpus, 488 composers. Ingestion
extracts the fundamental of each slice and ranks its most consonant
triad interpretations with per-slice normalised weights. Transitions
are counted over slice TRIPLES — the cadence `a -> b` followed by
`b -> c` with the middle reading shared — so every consistent
interpretation path informs the model and alternative readings of one
moment are never mistaken for movement. `Analysis/Markov.hs` normalises
the counts into per-source transition probabilities before the graph
write.

### The jazz graph (`:Change`)

The jazz corpus is a second graph in the same database,
`(:Change)-[:NEXT]->(:Change)`, its edges keyed per credit as
`:Cadence`'s are per composer (as counts, where the classical weights
are distributions: `DATA_MODELLING.md` §6). `stack run -- jazz` ingests
it from the corpus at `HA_JAZZ_CORPUS` and rewrites the `Change` label
alone. A `:Change` node is an anchor-relative
tone set at the size the chord symbol gives it, not reduced to a triad,
named by the jazz namer (`Rules/Import/Jazz.hs`) in a quality namespace
of its own, which `leadJ` reads and `lead` and `lead'` never see. `genJ`
has no consonance fallback: the graph alone is the pool, measured at
about 219 candidates a step with no dead ends.

One seek spec drives both graphs. Jazz names blend the `:Change` weights
and match keys by substring. A token that is exactly a classical
composer's key steers a walk over the whole jazz graph instead, and wins
where the name is also a substring of a jazz credit: at each step the current chord's most consonant
embedded triad asks the classical graph what that composer does next,
and jazz candidates containing one of the top recommended triads,
arriving by the same movement, are boosted by `steer` (3.0 unless set).
`genFrom` on a jazz context regenerates as jazz, and `attempt` takes
cadence favourability from the `:Change` graph.

---

## 7. TidalCycles Integration

Layer D turns a progression into playable pattern. Three ideas carry
most of it.

**The bridge.** `arrange (lo,hi) k (-9,9) LAYER voicing modifier
[patterns]` maps patterns of *voicing degrees* across the progression.
Degrees are indices into whatever chord is sounding, so a pattern
re-realises itself against changing harmony — which is what makes a
motif survive reharmonisation. Each note takes its pitch from the chord
selected at its onset and keeps it for its whole length, so a note that
crosses a change sustains rather than re-pitching. `arrange'` compresses the whole pattern
into each chord slot instead of letting it flow across them. The modifier
is any `Progression -> Progression`, applied before voicing:
`overlapF n` (`progOverlapF`) unites each bar's pitch classes with those
of the next n bars, `progOverlapB n` with the previous n, and
`progOverlap n` with both, for legato across changes. They take a
`Progression`, so they belong in that slot rather than on a generated
`ProgressionContext`.

**Voicings.** Five strategies (`Arranger.hs`; `fund` is in `Groove.hs`): `flow` (any inversion,
smoothest motion, solved by cyclic dynamic programming over the
progression *including* the wrap back to the first chord), `grid` (root
locked in the bass, smooth above), `lite` (raw intervals), `root`, and
`fund` (harmonic fundamental, for sub and kick).

`flow` also avoids consecutive fifths and octaves against the bass that
`grid` gives the same chords, each priced like a parallel between two
upper voices (`bassParallelCost` = 3), so a `flow` part sits cleanly above
a `grid` bass; the rule comes from continuo practice, where the hand is
chosen against the bass. `literal` is another name for `lite`.

The voice-leading engine (2026-08-20 pass) is seam-aware and
strictly-scoped:

- **Mixed cardinalities voice-lead for real.** A transition between bars
  of different sizes is costed by optimal monotone padding
  (`alignVoices`): the smaller sorted voicing is expanded by duplicating
  tones per the minimal-distance non-crossing alignment in which every
  voice of both chords participates, then the full cost function runs on
  the aligned pair. (Previously a flat 999 sentinel made such edges
  invisible to the DP — seam registers were arbitrary and the cyclic
  wrap objective silently vanished on mixed material.)
- **A held chord is strictly cheapest.** The cost total is floored at 1
  for any actual motion; bonuses (contrary, stepwise) discriminate among
  moving alternatives but can no longer beat stillness.
- **Chroma routing.** genP-provenance S/M layers, and the chordscale-
  derived S/M layers of gen/genJ contexts, are always voiced by
  `strataModeFlow` (lattice semantics: a fixed pitch lattice grounded
  on bar 0, each slot inflected onto the current bar's set by the
  minimum-cost bijection, so a held pattern index pedals its pitch and
  key changes arrive as accidentals, never as a jump to the new root);
  combination selectors over those contexts take the same
  route. Derived-layer detection requires a distinct mode layer whose
  every bar is chroma-sized (≥5 PCs) — so a substitution-downgraded genE
  context and a bar-substituted derived context both fall back honestly.
  genE contexts themselves never chroma-route: every selector —
  partners, pairs, the pentad, the pivot tones — honours the user's
  `VoiceFunction` through the real voice-leading DP.
  The general `flow`/`grid` DP handles all
  harmony-sized material — bars of ≤5 voices, uniform or mixed; ≥6-PC
  bars (hand-built scale sets) safety-route to the chroma engine
  (a 16-bar 7-PC DP costs ~107 s as bytecode and ~2.4 s compiled —
  slow either way, and answering the wrong musical question).
- **Attempt scoring measures the heard surface**: sorted absolute PCs at
  full cardinality (the previous extraction was unsorted and
  mod-12-wrapped, so root motion C→A measured 9 semitones; anchors were
  recalibrated empirically — see `Scoring/Progression.hs`).
- **Solves are shared across callers.** `solveFlow`/`solveRoot` are
  memoised on their input, so a 15-instrument Orchestra score solves each
  distinct progression once rather than 15 times. The memo sits on the
  solver rather than inside `arrange` because `lineHarmony ... grid`
  reaches the DP through `beat1PCs`, which an `arrange`-level cache would
  never see.
- **Compiled live sessions.** `live/system/bin/ghci` loads the library as `-O2`
  object code rather than bytecode. Measured on 5-PC bars: a 4-bar solve
  goes 0.317 s to 0.0065 s, 8-bar 0.958 s to 0.0212 s, 16-bar 2.390 s to
  0.0528 s (45–49×; `-O0` alone gives 7.7–10×). The object directory must
  be pinned. With no `-odir`/`-hidir` GHCi writes `.o` and `.hi` beside
  each source file, and every later session links those instead of
  compiling — after an edit, an ABI mismatch. The wrapper pins
  `.stack-work/live-odir`, private to it, so plain `stack ghci`,
  `stack build` and CI are untouched.

**Form and kinetics.** A form is a list of nodes (`Form.hs`), each
placed in seconds (`at`, `at'`) or bars (`rh`, `rh'`) and carrying three
signals: kinetics (0–1 intensity), dynamics (level), and the
progression in force. Between nodes the signals interpolate — or hold
and snap, with the primed constructors. `iK tempo nodes chordSelection`
bundles this into the `IK` context every launcher takes; `lK` builds the
same context from live signals instead of keyframes. Kinetics gate
`arrange` calls by range, so instruments enter and leave as the arc
crosses their thresholds. `withForm k f` hands `f` the progression in
force and switches with the form, for a pattern function of one's own.

Two more parts of the layer stand beside those three. **Score mode**
(`Score.hs`, with `Ornament.hs` and `Continuo.hs`) is the literal
counterpart of the kinetics workflow and takes its place in a launcher:
lines are written note for note in bar blocks, as scale degrees of a key
(`inKey`) or as chord degrees, and a continuo is realised from the
chords selected; `ALGORITHMIC_ORCHESTRATION.md` (Score mode) is its
reference. **The performer's panel** (`Info.hs`) is a thread beside the
streams. `display order k` starts it, together with the 12 Step's
display clock, which is a stream; the thread posts the bar, section and
chord in play to the monitor window over HTTP and the cues to the editor
over OSC, and plays nothing itself.

---

## 8. Design Principles

**Types enforce invariants.** Illegal states are unrepresentable where
practical: `PitchClass` arithmetic stays in ℤ₁₂; zero-form is maintained at
every boundary where cadences enter the system.

**Pure core, effects at the edges.** Music theory, scoring and voicing
are pure functions. `IO` appears only for database access, randomness
and pattern output — which is why the theory layers are testable
without Neo4j or TidalCycles running.

**Composable modifiers over configuration objects.** Contexts and
generation configs are built by composing small functions
(`invSkip 2 $ consonant $ hcKey "0#" $ hContext`), so any modifier can
be commented out and the remainder still means something.

**Eager forcing at the boundary.** Progression voicings and walking
lines are computed and forced at REPL evaluation time, not on the audio
thread — `arrange` and `lineHarmony` build and deeply force their caches
before returning a pattern, keeping lazy evaluation from deferring work
into the moment a note is due. The boot's `p` holds the same line for a
whole pattern: it asks for what the pattern is about to play before it
sends it (`unplayable`), so a pattern that raises is refused at the
prompt with its error and its stream keeps what it had. Tidal's own
answer to an error met in play is to step every stream back, the clock
among them.

**Separation of validity from preference.** The R→E→T split (Section 2)
is the design ideal: filters do not rank, scorers do not exclude. Two
known, deliberate leaks cross it — `applyDriftFilter` excludes using a
dissonance score (an E function acting as a filter), and the composer
blend drops zero-weight transitions (a scorer acting as a filter,
because a move a composer never made is absent, not merely unfavoured).
Both are documented rather than hidden; anything new should hold the
line.

---

## Appendix: Glossary

| Term | Meaning |
|---|---|
| **Cadence** | A relative harmonic transition: function, root movement, zero-form intervals |
| **CadenceState** | A cadence plus its absolute bass and enharmonic spelling |
| **Chord** | An absolute sonority: root plus intervals |
| **Confidence** | Per-edge sum of the sparse per-composer weights on `:NEXT`; what a `"*"` query ranks on |
| **Drift** | Constraint on dissonance direction across a progression (`consonant`/`dissonant`) |
| **Entropy** | Dial (≥ 0) targeting rank `entropy·10` in the scored pool (gamma shape `entropy·10 + 0.5`, capped at the pool's last index); how far down the ranking traversal reaches |
| **Form node** | A timed point carrying kinetics, dynamics and a progression |
| **Kinetics** | Continuous 0–1 intensity signal driving range-gated arrangement |
| **Key area** | A contiguous span governed by one key: 12 major + 12 composite minor candidates in the chordscale analysis |
| **Key form** | The per-bar realisation of a composite minor key: natural (relative-major set), harmonic, or melodic |
| **Chordscale** | Whole-progression key-area analysis deriving gen/genJ S (pentatonic) and M (mode) layers (`Analysis.KeyArea`) |
| **Layer (T/S/M/TS/TM/SM/TSM/PT)** | A view of one progression context: stored layer, pairwise/threefold union, or the shared pivot tones |
| **Partner chain** | A genE S/M layer: an independent corpus walk sharing tones with the foundation per bar |
| **Pivot tones (PT)** | The pitch classes common to all three layers of a bar (a dyad on common-dyad bars, the hub tone on base-anchored bars); a bar whose layers share none plays its triad |
| **Modulo wrap** | Index wrapping that lets infinite patterns run over finite progressions |
| **Movement** | Classified motion between two chords: root to root in the classical graph, bass to bass in the jazz graph |
| **Strata / Tristrata** | Canonical pentatonic set / curated group of three whose pair-unions are diatonic |
| **Voicing** | Distribution of a chord's pitches across register |
| **Zero-form** | Intervals normalised to begin at pitch-class 0 |

---

## File Locations

| What | Where |
|---|---|
| Public API | `src/Harmonic/Lib.hs` |
| Generation entry points | `src/Harmonic/Framework/Builder.hs` |
| Constraint types | `src/Harmonic/Framework/Builder/Types.hs` |
| TidalCycles boot file | `live/BootTidal.hs` |
| Compiled-session wrapper | `live/system/bin/ghci` |
| Session launcher | `live/system/bin/livecode` |
| SuperCollider startup | `live/superdirt_startup.scd` |
| Editor configuration | `live/system/pulsar/` (reference copies) |
| Interactive guide | `live/USER_GUIDE.tidal` |
| Neo4j compose config | `docker-compose.yml` |
| Package definition | `package.yaml` |
| Tests | `test/` (mirrors `src/` structure) |
