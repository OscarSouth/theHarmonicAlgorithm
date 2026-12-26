# Changelog for theHarmonicAlgorithm

__________________________________________________________________________________

## Version 3.3.0 (2026)

The orchestra plays on more than one module. Every instrument function reads
its channel from a `Rig` (its range stays its own), and the boot file declares which one —
`rig = jv1010` at home, `rig = nanoSynth` in the studio — so a performance
file names instruments and never channels, and the same `strg f k $ d 0.8`
block sounds on either. The Roland JV-1010 keeps its library-fixed map;
the Alesis NanoSynth joins it with the 2021 concert voices in the JV-1010's
channel order (one section per channel, pizzicato on 12 and the continuo on 7
as on the JV, channel 6 left blank for the Moog Mother-32, the other
articulation tags identity, channel
10 shared with the MPC service lane by note band, the kit's tambourine, woodblock and
triangle above the pads — `tambourine`, `woodblock`, `triangle` join `bassdrum` and
`tamtam` as rig-named percussion) and a
cold configuration — bank and program on every channel, then level, pan,
depth, modulation and expression — sent once by `setupRig` or walked block
by block in `live/docs/NANOSYNTH_CATALOGUE.tidal`. The module's program
list and operating facts are in `documents/NANOSYNTH.md`.

Score mode writes note for note in the same blocks as the generated material.
`inKey D "major"` is a one-bar progression (tonic triad on T, the key's
pentatonic on S, the mode on M) that goes where any progression goes; every
orchestral instrument gains a literal form — `flute' M 1 "p" k degrees` beside
`flute T (0,1) k vl flow Soprano` — that reads written degrees against a layer
of the chord current at each onset, with the same range, channel, articulation
tags and bass anchor, so a transcription, a fixed bass line or a hook follows
a generated or recalled progression as readily as a key. `bars b1 b2 $ pat`
places a block on score bar numbers (each on its own clock), `score pre` and
`preroll pre` run the piece and the form behind a pre-roll, the form's nodes
are the dynamic arc, `dyn` the mark table and `ramp` a bar-length line. The
2021 concert files port onto it line for line (`live/examples/04-SCORE.tidal`).

Kinetics bands are half-open: a line's `(lo, hi)` plays from `lo` up to but not
including `hi` (a band reaching 1 includes 1), so bands that meet hand over at
the shared value and a voice written in both never sounds twice. The MiDiNiNjA
X3 firmware the home rig runs now lives in `firmware/x3/`, and the display
protocol (CC 113–118 on channel 10) stays inside SuperCollider: it drives the
LEDs and never reaches the wire.

A pad controller plays the harmony: `pads "harp"` points an MPC Studio's sixteen
pads at one of the rig's instruments, a third up each row and a fourth across
each column on a fixed letter anchor, re-pitched and lit by the chord,
pentatonic and mode in play. `pads` also takes a `blend` of several instrument
lines, each stepping from the pad's note through its own layer inside its own
kinetics band. Pad pressure shapes a held note's dynamics, and
`strip` reads its touch strip as a control for live kinetics, the strip's
lights showing a form's progress or the level in force.

__________________________________________________________________________________

## Version 3.2.0 (2026)

Progressions outlive the session. `save "verse" s` prints a generated or
hand-built context as a chart — one bar per line, the T | S | M layers side
by side, a strata column for `genP` material — shaped as a complete
`verse = recall …` statement. Pasted into the live file, that block binds
the identical context in any later session: every note in its stored
spelling, every chord name (the graph key `genFrom` and `seek` depend on),
every approach movement and every bar of strata provenance. `recall` is
pure, so saved progressions re-evaluate freely and can be hand-written in
the same lead-sheet idiom (`"C E G | C E G | C E G"` names itself through
the corpus namer). The emitted text is parsed back and compared before it
is printed, so a block that would not round-trip is reported, never
emitted.

The sub grows with the form. `subKick'` takes a list in each of the four
slots (maximum length, onsets, manual offs, kick) and walks every list across
the kinetics range on its own grid, the way `lineHarmony` already walks its
pattern list — N items, N equal windows — so a held drone, a sparse
euclidean groove and a rotating, phasing peak pattern are one block, and the
kick can interlock with the sub where the energy is. `subKick` is unchanged,
the all-singletons case.

__________________________________________________________________________________

## Version 3.1.1 (2026)

A consolidation patch. The rig now runs from two machines: the Linux port
lands with an installer, the studio rig gets one channel map with one owner
per channel, and the AIRA units arrive on it as four performable layers.
Alongside, the sub holds by note duration, the harmonic instrument `hmnx`
plays the harmony as cittern overtones, and form-relative cues place
one-shots on the bar.

### Live Environment

**Portable layout** — everything the Pulsar plugin does not resolve by name
moves one level down: `live/system/` (the `ghci`/`ghc-pkg` wrappers, the
launcher, `SafeMIDIOut.sc`, the LED coordinator, the Q-Link bridge, the
Pulsar reference copies and the snippet library) and `live/docs/` (the
interactive guides). `SafeMIDIOut.sc` is a tracked file installed by
symlink, not a comment block to paste; `livecode` is POSIX `sh` and finds
Pulsar on either platform; `superdirt_startup.scd` locates its own files and
chooses sample rate and MIDI binding per platform.

**Linux installer** — `scripts/install-linux.sh` wires a fresh machine
idempotently (`--check` reports without writing); `scripts/pulsar_config.py`
and `scripts/pulsar-apply-patches` keep the editor settings, the console
bridge (`scripts/tidal-monitor/`) and the atom-hydra patch (no audio
analysis, 60 fps default, whole-file eval) in step. `documents/PORTING_NOTES.md`
records every divergence the port found — most fail silently.

**Studio rig channel map** — one owner per channel: soft synths on 1/2/7,
DFAM on 3/4/5, Mother-32 on 6, bass on 8, drum machines on 9, the MPC
programs on 10/11/12, the AIRA units on 13–16. The launcher snippets
(`grnd`, `mini`, `jura`, `hmnx`, `slce`, `kgrv`, the AIRA four) carry the
map; the studio rig and the JV-1010 orchestra are never live together.
`documents/LIVE_ENVIRONMENT.md` documents the rig end to end — editor, boot,
channel map, MPC programs, AIRA — and `ALGORITHMIC_ORCHESTRATION.md` is the
JV-1010 orchestra alone again.

**The AIRA program** — The Roland S-1 and P-6 become four performable
layers rather than two unused CC maps: `s101` (S-1 synth voice, ch 13),
`gnlr` (P-6 granular engine, ch 14), `smpl` (P-6 pads, ch 15) and `auto`
(P-6 focused pad played chromatically, ch 16), each with its own Pulsar
block and its own stream in `launch`. The P-6's three channels are
received independently, so its layers sound together.

The P-6 carries one control-change set, shared between the granular and
auto layers; every control defaults to the granular channel and a postfix
channel retargets it. Composite controls sit over the raw CCs where
several parameters move as one musical thing — `p6scrub` (playhead),
`p6cloud` (grain density), `p6chaos` (instability), `p6src` (granular
source by pad number, so the source is sequenceable) and `p6env`; on the
S-1, `s1chord`, `s1env` and `s1mix`. `Devices.P6` is renamed throughout
to the library's all-lowercase convention, and `p6pad` is corrected to
the 1-based indexing `p6trig` already used — the two disagreed by one.

A `cc` insertion snippet drops a modulation line into a synth stack, the
counterpart to `rr` and `slate` that the snippet library's own
methodology note had described but never carried.

**Device parameters speak their own units** — every control on the S-1 and
P-6 now takes the unit the device uses, calibrated against Roland's parameter
documentation rather than a normalised 0-1 guess. `p6coarse 2` is two
semitones, `p6headspeed 1` is normal speed (`0` freezes, `-1` reverses),
`p6spread 50` is fifty percent, `s1chord 4 7 11` is a major seventh.

Sixteen controls turned out to be discrete selectors typed as continuous, with
no reliable way to choose a filter type, LFO waveform, oscillator range,
polyphony mode or envelope mode; `s1chorus` is a chorus TYPE and was
documented as a level. These now take 1-indexed integers with the ordered list
in each Haddock. `s1chord`'s key shifts are semitones, which closes its
outstanding TODO — Roland gives Voice Key Shift as -12 to +12.

Each abstracted control also gains a primed variant taking the exact number
the device displays — `p6cutoff' 127.5` is `p6cutoff 0.5` — for dialling in a
patch read off the unit. Most are 0-255; `p6level'` is 0-127 (100 = 0 dB), the
two delay times are 1-740 ms, and `s1oscbend'` is 0-240 (120 = ±1 octave).
Controls already in device units take no prime, since they are already the
number on the display.

Controls whose device scale is opaque, or whose taper Roland leaves unstated,
keep their 0-1 input: cutoff, resonance, sends, and every envelope time.
`p6headpos` and `p6grainsize` stay fractions because Roland defines them as
"0.000 to sample end", which depends on the loaded sample. `p6raw` and `s1raw`
send any CC with a raw 0-1 value, since the CC-to-parameter mapping is
inference — Roland publishes the two halves in separate documents.

**Ghost sidechain** — `Harmonic.Interface.Tidal.Utils.pump` builds a ducking
gain envelope from a struct pattern, a depth and a release: every onset drops
the gain to `1 - depth`, which recovers exponentially over the release. A
cycle is a beat (`cps = bpm/60`), so the release reads in beats. `s1pump` and
`p6pump` drive it into each device's gain stage — expression (CC 11) on the
S-1, which has no CC 7, and Level (CC 7) on the P-6, which is the granular
engine's own gain.

The envelope is a stack element, never applied to a note pattern: Tidal splits
every note once per overlapping envelope step, so `|*`, `*|` and `#` all
fragment what they touch — a held note re-triggers once per step. Ducking note
velocities instead wants a gain pattern coarser than, and aligned to, the note
grid. Nothing clamps a release longer than the gap between onsets; two
envelopes then interleave and the older tail cancels the newer duck.

**No launcher-named wrappers** — the named channel wrappers in
`Harmonic.Interface.Tidal.Instruments` (`moog`, `s101`, `juno`) are gone,
and none took their place: a wrapper and a launcher block of the same name
shadow each other in the session, and the corpus gate caught exactly that.
Blocks own their channel with the `ch N` postfix; the module keeps `ch`,
`p10`–`p16`, the studio-rig channel map and `pad`.

### Groove, Instruments and Form

**subKick holds by note duration** — each sub note runs from its onset to
the next kill boundary with `legato 1` (`holdToNext`); no CC64 is sent. The
MPC sub program does not treat the pedal as a damper, so a pedal-held note
was unkillable; the LED coordinator follows the real note-offs.

**`hmnx`** — the Harmonic Algorithm's own instrument: the harmony as natural
harmonics of the Electric Contrabass Cittern through the MPC keygroup on
channel 11. `composite` indexes the thesis's composite overtone series —
every harmonic the fixed instrument `ecbc` holds (A2 E3 G3, lever B3 and C4,
as the keymap does), filtered to the bar's voiced tones and compressed to
`0, 1, 2 …` from the bottom, looping so `-1, -2, -3` reads from the top. Only
the harmonic context limits the space; no voice function or tuning is
stated. `harmonics` is the same mapping restricted to one string (isolate,
mute, sustain), and `overtoneMap s T [pat]` prints what the ints hit in
thesis notation for each chord of a progression. `mono'` / `retrig` is
latest-note-priority monophony, the opposite of Tidal's `mono`.

**Form-relative cues** — `mark` / `mark'` (`markbar` / `marksec`) place a
stacked list once per form loop at a bar or a second, in lockstep with the
kinetics signal and not gated by it; `pad n` is an MPC misc-sample pad on
channel 12 (`padbank n b` addresses it by the MPC's banks of sixteen).
Time-unit doctrine across the library: unprimed = bars, primed = seconds,
so `display k` now shows the bar number and `display' k` elapsed seconds.

## Version 3.1.0 (2026)

Version 3.1.0 builds on the generational overhaul of 3.0.0, adding a lot of
musical correctness changes, expanding on 3.0.0 features to push them to new
levels of musical maturity, plus significant performance optimisations to
drive the increasingly heavy musical machinery -- we're now both more powerful 
than ever and faster than ever, by orders of magnitude.

A significant addition is the `genJ` generation route, which introduces an
entire new corpus trained on jazz standard repertoire, implementing a markov
walk through a much jazzier (:Change) space with an un-fixed voicing size. 

Along with `genJ`, the new-as-of 3.0.0 `genE` (an extended version of `gen`)
has been conceptually expanded into a fully featured polytonal generator,
producing 3 tonal-context compatible harmonic progressions, sharing exactly
4 tones in combination of any 2, and 5 tones when merging all.

Further, music-literate key area detection has been added, and as well as
augmenting the walking bass algorithm, this module is used to generate
musically correct modes and pentatonic scales over all `gen` families, 
apart from `genE` which has it's own polytonal combinatory paradigm.

The four families are much more coherrent now:

`gen` -- Triadic progressions with compatible pentatonic and mode layers.
`genE` -- Triadic polytonalism.
`genJ` -- Extended voicing jazz changes, with pentatonic and mode layers.
`genP` (I-XII) -- Authors own 'new system of music harmony organisation'.

### The Corpus

**corpus-v3** — Big improvements to data modelling and loading
which cumulatively add a higher quality graph and a whole new genre.
One published dump now carries both graphs: the classical
`:Cadence` transition graph (488 composer keys) and the jazz `:Change`
graph, loading with a single `neo4j-admin database load`.

**The jazz corpus** — The Bunks Jazz-Chord-Progressions-Corpus (2,612
tunes of leadsheet harmony, ISMIR 2023) ingests via `stack run -- jazz`:
all 123 chord qualities map to curated tone sets, symbols parse to
variable-arity pitch-class sets (2–6 tones), slash basses anchor the
zero-form, and the jazz namer names the entire corpus with zero refusals.

### Jazz Generation (genJ)

**`genJ` / `genJ'` / `genJ''`** — A Markov walk over the `:Change` graph
with variable voicing sizes, driven by the standard modifier chain
(`seek "*" $ cue start $ len 8 $ entropy 0.3 $ genJ`).

**One seek spec, two corpora** — Jazz names blend by corpus weight
(`"monk:60 coltrane:40"`, substring-matched); classical names steer the
jazz walk toward that composer's most plausible moves (`steer` sets the
strength); both combine freely in one string.

**`leadJ`** — Cue from a leadsheet symbol in the jazz-quality namespace.

**Full tonal-context obedience** — `hcKey`, `hcRoots` (including the
`rise`/`fall` direction specs, resolved per step exactly as in the
classical walk), `dissonant`/`consonant` drift and `hcPedal` all apply.

### Polytonal Generation (genE)

**`gen4` becomes `genE` — and changes species** — The four-note fusion
family is retired. `genE` now generates a foundation layer byte-identical
to `gen` plus two corpus-valid partner chains, sharing exactly two
pitch classes with the foundation per bar and unioning to exactly five.
Any two layers sound a 4-note structure; all three, a 5-tone pentad.

**Layer selectors** — `T | S | M | TS | TM | SM | TSM | PT` (pairs, the
pentad, the pivot tones), on every instrument and `arrange`, for every
family.

**Divergence-ranked attempts** — `attempt` scores all three layers (half
foundation, a quarter each partner) plus a divergence axis measuring how
far apart the layers stand. Divergence competes with quality rather than
breaking ties: raising K raises both.

**Surface** — `genEReport` prints every layer view; `genFrom` regenerates
polytonal contexts; design in `documents/POLYTONAL.md`.

### Chordscale Layers (gen / genJ)

**Real Pentatonic and Mode layers by key-area analysis** — A cyclic 
Viterbi infers over the progression. The M layer is the key expressed
as the mode on each bar's root; S (strata) is the anhemitonic pentatonic
best covering the bar's guide tones with the fewest changes across the
progression, allowed outside the key only where the harmony demands it.
Theory and calibration in `documents/CHORDSCALE.md`.

### Walking Bass

**Jazz bass vocabulary** — The walk reads jazz harmony as a bass player
does. A curated per-beat algoritm plots musically viable linear harmony
lines that play though harmonic state, rather than vertically define it.
Usable as a walking bassline, or malleable into other groove and melody.

**Key-area connectors** — Connector tones draw on the same key-area
analysis behind the chordscale layers.

### Generation Engine

**Context-aware auto-cues** — More intelligent cue/starting draws.
Cues are now always viable inside the context harmonic space.

**Four families, one contract** — Progression combinators preserve family
and provenance (`fuse`, `rotate`, `excerpt`, `reverse`, `expandP`,
`interleave`, octave `transposeP`); bar-substituting edits (`insert`,
`switch`, `clone`) downgrade honestly. Regen seams are walk-valid by
construction, traces renumber onto source bars, and empty sources refuse
loudly.

**Loud filters** — Unrecognised tokens in any overtones/key/roots string
are named once per generation; `fall <1,2>` parses with the space; prime
notation and subtraction work identically in every context.

### Performance

**Shared voicing cache** — One voicing solve serves every instrument in a
launcher, the walking bass's beat-1 lookup included. A fifteen-block
tetrad launcher: 3.59 s → 0.20 s; evaluating a launcher no longer
interrupts the audio.

**Compiled live sessions** — `live/bin/ghci` loads the library as
optimised object code: a sixteen-bar five-tone voicing solve drops from
2.39 s to 53 ms. Voicings are identical; plain `stack ghci` stays
interpreted for development. One object-code session at a time is
enforced by a PID lock; concurrent spawns (the editor's autocomplete
probe) fall back to bytecode.

**Steady-state walking bass** — 0.1 ms per cycle, jazz and tetrad alike;
cache misses are silent rather than writing to stderr from the clock
thread.

### Live Environment

**The rig, documented** — `documents/LIVE_ENVIRONMENT.md` covers editor
configuration, boot-file resolution, MIDI routing, SuperCollider startup
and the failure modes worth recognising; `live/bin/livecode` and
`live/pulsar/` version the launcher and editor pieces as a worked example.

**A gate for performance files** — `scripts/ci/check_corpus.py`
type-checks real performance files against the library on every CI run.

**Snippet curation** — The Pulsar snippet library tightens to 22 prefixes
around a stated rule: a snippet prepares a repeated, fiddly syntax path.

### Housekeeping

**GPL-3.0** — The project is now licensed GPL-3.0 (was BSD-3-Clause),
matching its strongest dependency: the TidalCycles interface links
GPL-3.0 libraries.

**Toolchain** — Stackage lts-24.56 / GHC 9.10.3 / TidalCycles 1.10.3;
GHC2021 with a project-wide `OverloadedStrings` default; zero warnings
under `-Wall`.

**Docs** — The user guide gains SECTION 21 (jazz generation) in both
lockstep halves; third-party notices consolidate into `NOTICES.md`;
`documents/CHORDSCALE.md` and `documents/POLYTONAL.md` are new.

## Version 3.0.0 is here! (2026)

Version 3.0.0 is a complete rebuild. The Harmonic Algorithm has grown into a
live performance instrument built around three interlocking systems: **The
Harmonic Algorithm** — the R→E→T generation engine, now capable of channelling
and blending the harmonic sensibilities of over 460 composers from the Yale
Classical Archives Corpus; **The Spectral Narrative** — a form and kinetics
framework that programs macro-level compositional arc as data, in wall-clock
seconds; and **Algorithmic Orchestration** — a full virtual orchestra of 15
instruments brought into the TidalCycles live coding environment.

The design throughout is composable. Harmonic contexts, generation parameters,
voicing strategies, form structures, and orchestral assignments are all small
pieces that can be combined, overridden, or commented out and inferred.
The aim is an instrument you can navigate fluidly in real time.

### Harmonic Generation

**Composer Blending** — Channel a single composer's harmonic style, blend
multiple with weighted ratios (`"debussy:0.75 bach:0.25"`), or aggregate across
the full corpus with `"*"`. Blended composers get a portmanteau name in the
output. Composer names are matched case-insensitively, at both parse and
corpus-lookup time — `"Bach"`, `"BACH"`, and `"bach"` all resolve identically.

**Offline Mode** — Pass `"none"` as the composer string to bypass the graph
entirely and generate using only the fallback mechanism. No Neo4j required.
Progressions are shaped by context filters (overtones, key, roots, drift,
inversion spacing) and entropy — fully musical, without corpus-trained style.

**Entropy Control** — A single float (0.0–1.0) dials between the familiar and
the surprising. At 0.3 the algorithm favours the most common cadences — safe,
consonant. At 0.8 it reaches into less-travelled harmonic territory for 
unexpected turns and distant modulations.

**Dissonance Drift** — `dissonant ctx` and `consonant ctx` shape the tension
arc across a progression. The algorithm selects the best musical choice meeting
the constraint — not just the most or least dissonant option.

**Bass Direction** — Force the bass line to ascend or descend stepwise through
the filtered pitch space for roots with `rise`/`fall` in the roots string. 
A numeric suffix skips notes: `rise2` selects every second, `rise3` every 
third, up to `rise6` for a tritone leap in a chromatic context. 
Combine with key and root filters to shape the path. Bracketed step lists give
per-step control: `rise<1 2 3>` rotates through step sizes across successive
generation steps, `rise<1,2>` picks one at random each step, and a trailing
`?` makes the direction optional for that step rather than mandatory.

**Inversion Spacing** — `invSkip N` enforces a minimum number of root-position
chords between any two inversions — direct control over harmonic density and
stability across a progression.

**`lead`** — Construct a starting state from a readable string: `lead "E min
(5)"` gives E minor arrived at by ascending five semitones. Root, quality, and movement are
each optional, falling through to random when omitted.

**Octatripentatonic Generation (`genP`)** — A second generation mode layered
over the same R→E→T engine, not a parallel generator. Eleven canonical
five-note strata (`I`–`XI`) are grouped into twelve tristrata, each a trio of
strata whose pairwise unions form a seven-note diatonic mode and whose triple
union forms the eight-note octatripentatonic set. `genP`/`genP'`/`genP''` walk
the strata graph bar by bar while the underlying triad generation stays fully
constrained by it; 33 `genI`–`genXI` aliases (plain and `'`/`''` diagnostic
variants) fix the starting strata for quick access. `hcTristrata` locks
generation to one tristrata; `relStrata`/`absStrata` set per-bar position
within it, relative or absolute. Every progression now carries three parallel
layers — triad, strata, and mode — selected with a `Layer` (`T`/`S`/`M`)
argument on `arrange`, `instrument`, and `divisi`; the strata and mode layers
get their own dedicated voicing strategy, `strataModeFlow`, alongside
`flow`/`grid`/`lite`/`root`/`fund`.

**Rank & Select (`attempt`/`viability`)** — `attempt N K` runs up to `K` full
generation passes, stops early once `N` of them are viable, and keeps only the
single highest-scoring progression — scored on root motion, voice leading,
cadence favourability (online, from the corpus), and mode validity.
`viability T` sets the score floor a pass must clear to count (default `0.6`).
Works identically online and offline. At Verbose (`gen''`), a full scoreboard
prints every attempt's per-term scores with a `← PICK` marker on the winner.

**Four-Note Generation (`gen4`)** — A third generator family alongside `gen`
and `genP`: every bar carries a 4-note chord. Each step selects a triad
through the same corpus-trained walk, then fuses in one more tone from the
R-valid palette (most-consonant-first, drawn at the same entropy); the walk
continues from the fused chord's most consonant embedded triad, so the added
tone can reinterpret the harmony while generation stays fully online.
`quad` is the underlying modifier (`gen4 = quad gen`; `genFrom` is
family-aware — a 4-note source regenerates 4-note bars automatically,
families never mix); `lead'` builds cues from explicit note-name lists
(`lead' "Eb Gb Bb Db"` → Eb m7). Shipped alongside: chord names now print at
full cardinality everywhere (4-note chords no longer display reduced to
triads), and multi-bar voicings of 4+-note material under `flow`/`grid` stay
in register.

### Voicing

**Five Voicing Strategies** — `flow` finds the smoothest path through the full
progression using cyclic dynamic programming. `grid` keeps the root locked in
the bass with optimised upper voices. `lite` gives the raw intervals. `root`
extracts the root as a melodic line. `fund` always returns the harmonic
fundamental regardless of inversion — essential for kick drums and sub bass.

**Rebuilt Voice Leading Engine** — Voicings are now solved globally across the
entire progression including wrap-around, producing the kind of smooth contrary
motion and minimal leaps that previously required manual arrangement. The
improvement in voice smoothness is audible. The cost function checks parallel
5ths and octaves across every voice pair, not just adjacent ones, penalizes
register-exchange leaps (opposite-direction leaps of a 4th or more between two
voices), and rewards contrary and stepwise motion. Bar 0 of every progression
anchors to a compact root-position voicing rather than being left to the
solver, so the whole progression starts from a predictable register.

**Seam-Aware Voice Leading** — Mixed-cardinality transitions (a triad into a
4-note chord, a 5-note set into a triad) are now voice-led for real: the
smaller voicing is padded by an optimal monotone alignment — the larger
chord's outer and inner voices lead the smaller's — and the full cost
function runs on the aligned pair. A held chord is strictly cheaper than any
motion. Chroma layers (genP's 5/7-PC strata and modes) route by provenance to
their dedicated engine, whose octave placement now maximises common-tone
overlap so shared tones pedal in register; hand-built scale-sized sets (≥6
voices) safety-route there too. `genFrom` is family-aware — a 4-note (gen4)
source regenerates 4-note bars automatically, and families never mix.
Attempt scoring's voice-leading axis measures the heard surface at full
cardinality, with empirically recalibrated anchors.

**Walking Bass Lines (`lineHarmony`/`walk`)** — A three-pass deterministic
bass-line generator, distinct from the chord voicings above: chord tones land
on beats 1 and 3, a weighted connector pool (diatonic approach, chromatic
leading tones, chord-tone bonuses) fills beats 2 and 4, and the line is built
once as a pure function of the progression rather than sampled per query.
Entropy isn't set by hand — it's derived from the progression itself, blending
root-motion angularity with chord-internal dissonance. Register is fixed to
double bass (E1–C3). Feed it a `genP`-derived progression and it automatically
reweights toward that bar's strata pitches and drops chromatic passing tones
entirely, keeping the line inside the octatripentatonic set.

**Performed-Sequence Walking** — The walk follows the bars the audience
actually hears: `warp` reorderings and `rep` repeats are resolved at eval time
and the line is synthesised over that performed order, so approach tones aim
at the true next chord and a repeated bar walks on rather than photocopying
itself (consecutive repeats alternate root and fifth on beat 1). Non-periodic
selections fall back to stored order with a printed notice.

**Walking-Bass Musicality Overhaul** — Strong beats are consonant anchors: an
explicit beat-3 consonance table (P5, then root, then 3rds) replaces the old
root-motion heuristic, scaled by a progression-level consonance measure so
consonant material walks stricter and dissonant material earns tension
licence. Beat-1 contour gains soft direction persistence, a register-centre
opening anchor, and loop-aware closure; connectors gain Willis's sandwich and
Minor-Thirds passing rules, backed by a Markov-safe regional key inference
that never touches the generation path. Dynamics now steer the walk too:
quieter-than-mean bars lift the register arc, louder bars settle it, and a
sudden drop resets the line to its lowest note.

### Arrangement

**Rewritten `arrange`** — V2 arrangement had two persistent problems: erratic
behaviour at TidalCycles cycle boundaries, and notes crossing a harmony boundary
would generate a spurious new onset rather than sustaining. Both are fixed. Notes
now sustain naturally through harmony changes; new onsets only occur within the
harmonic boundary that the note began in. `arrange` maps the input pattern across
progression states — the pattern runs at its own speed, pitch-mapped to whichever
chord is active at each onset.

**`squeeze`** — An alternative where the pattern plays within each state rather
than across them. Each chord slot gets the full pattern from the start, compressed
to fit its duration. Use when you want per-chord pattern distribution; use
`arrange` when the pattern should flow independently of harmony.

**`warp`** — Defines the chord selection pattern in mininotation:
`warp "[1 2 1 3]/4"` steps through chords 1, 2, 1, 3 over four bars. The
divisor maps directly to physical bars, so the harmonic rhythm is readable at a
glance. Any TidalCycles operator — probabilities, euclidean rhythms, palindromes
— applies. `rep prog 1` auto-derives the selection from a progression's length for
the common case of N bars per chord.

**Overlap** — `overlapF N` (and `overlapB`, `progOverlap`) expand a chord's pitch
set with pitches from neighbouring chords, producing natural sustain and legato
across harmony changes.

### Progression Tools

**Progression Manipulation** — `rotate`, `excerpt`, `transposeP`, `reverse`,
`fuse`, `fuse2`, `interleave`, `expandP` reshape generated harmony in real
time. Position operations `insert`, `switch`, `clone`, `extract` edit individual
bars. `progOverlap`, `progOverlapF`, `progOverlapB` expand a chord's pitch set
with pitches from neighbouring bars for natural sustain. All composable — chain
them for complex transformations.

**Explicit Construction** — Build progressions by hand with `fromChords`
(pitch-class lists), `prog` + `notesToPCs [C, E, G]` (readable note names), or
`fromCadenceStates` (full state construction with explicit root movement).
Define musical sections and assemble them into different formal arrangements.

**Three-Part Filtering** — Overtones, key signatures, and root motion filters
in a single composable chain. Removal syntax (`-Bb'`) subtracts specific
pitches. The filter shapes musical character as much as the notes themselves.

**Regenerate In Place (`genFrom`)** — `genFrom s a b` regenerates only bars `a`
through `b` of an existing progression — 1-indexed and wrap-aware, so
`genFrom s 4 2` on a 5-bar progression regenerates bars 4, 5, 1, 2 and leaves
bar 3 untouched. The cue is auto-inferred from the bar immediately before the
range. Progressions carrying strata/mode layer provenance are spliced
strata-aware, coherently regenerating all three layers across the seam;
legacy triad-only progressions fall back to the original splice-and-fix-seam
behaviour. Composes with `attempt`/`viability` and the rest of the modifier
chain.

### Groove

**subKick** — MPC-style kick and sub bass logic that follows the harmonic root
of the current chord. The low end always locks to the harmony, even as the
progression changes underneath. Complimentary MPC program will be provided.
Sub-bass LED indication (CC 20-31, one per pitch class) is no longer computed
and dispatched from Haskell — it's now derived externally, SC-side, from the
sub channel's outgoing MIDI traffic. Only the kick's high-C indicator (CC 32)
still emits directly from the generation engine.

**Drum Pattern Library** — Around 200 hand-programmed grooves spanning 21
genres — from afro-cuban, dub, and jazz to phonk, techno, and trance — live in
`live/drumpats/`, each playable through the `kgrv` interface on its own
dedicated orbit. `noteoff N` shapes any drum gate pattern's note-length to a
fraction of a bar (or extends it to the next onset if shorter) — pair with
`# legato 1` to hear the cut. `swing8`/`swing16` add proportional swing at the
8th- or 16th-note level for jazz, funk, UK garage, and house feels.

### Form & Kinetics

**Form & Kinetics Framework** — Programs macro-level compositional arc as data.
Forms are defined in wall-clock seconds and loop endlessly, with continuous
interpolation for kinetics and dynamics, and discrete progression switching at
defined nodes. Concise, explicit, long form evolving and dynamic structure.

**`at` / `formK`** — Declare form nodes with `at time kinetics dynamics
progression`, realise into looping TidalCycles patterns with `formK bpm nodes`.
Single-node forms produce constant signals, recreating formless behaviour.

**`at'` / `rh` / `rh'` — snap transitions and bar-based nodes** — Two orthogonal
axes on every form node: time unit (`at` seconds, `rh` rehearsal-mark bars) and
transition (unprimed smooth-ramp, primed `'` snap — hold then jump on the exact
time). Mix freely in one form; `rh'` snaps a bar-aligned scene cut, `at'` a
seconds one. The 12-step display still reads the form in seconds.

**`ki` / `slate` / `withForm`** — Range-gate patterns by kinetics level, combine
gated layers into stacks, and reactively switch progressions as the form
unfolds. Instrument layers activate and deactivate as the signal rises and falls.

**Live Kinetics (`lK`)** — Builds an `IK` context directly from live
`Pattern Double` signals — an LFO, a random walk, an incoming MIDI CC —
instead of a pre-programmed `at`/`rh` timeline, with the same downstream
range-gating and dynamics behaviour as `iK`. `kinPick` dispatches between a
list of patterns by partitioning `[0,1]` into matching windows and playing
whichever pattern the current kinetics signal falls into. `display'` is a
bar-counting variant of `display`, broadcasting loop length and the current
1-indexed bar as MIDI CC rather than elapsed wall-clock seconds.

### Algorithmic Orchestration

**Instrument Functions** — 15 pitched instruments — `flute`, `oboe`,
`clarinet`, `bassoon`, `horn`, `trombone`, `basstrom`, `harp`, `timpani`, and
the full string section — each with physically accurate MIDI range clipping.
Assign a voice and a kinetics range; the instrument handles everything else.

**VoiceLines / Voice** — SATB voice assignment with `8va`, `15va`, `8vb`,
`15vb` octave shifts for fine register placement across the full orchestral
range.

**String Articulations** — `pizz`, `spicc`, `marc`, `legg`, `arco` channel
aliases for instant timbral switching per instrument block.

**Divisi** — Split a section or a single instrument+voice into independent desks
with equal-power (`1/√n`) loudness compensation. Primed `VoiceLines` fields
(`soprano'`, `soprano''` …) hold each desk's line; primed `Voice` constructors
(`Soprano'`, `Bass8vb'`) select it, composing with the octave suffix. `divisi N`
auto-wraps an instrument into `N` tier-reading desks; `# divisi2` / `# divisi3`
are standalone volume tags for hand-built desks that differ in articulation or
entry.

**Motifs** — Recurring material as plain patterns: a `Pattern Bool` rhythm and a
`Pattern Int` contour (voicing degrees that auto-track harmony). `mirror` (melodic
inversion) and `>:<` (combine a rhythm with a fragment) fill the gaps the standard
Tidal developments (`rev`, `slow`, `fast`, `|+`, `<~`, `struct`) leave. A per-piece
one-statement panel binds `rhythm`/`contour`/`motif` (with `'`/`''` tiers); editing
a slot and re-executing reprograms the piece. Clave/bell rhythm shorthands
(`son32`, `rumba32`, `bossa32`, `bellpat32`) live in the boot file (`rumba32` fixed
— it had duplicated `son32`).

**Section Blocks + Timbral Blends** — `wind`, `brss`, `strg`, `perc` group
instruments into sections. `chalumeau`, `pastorale`, `brillante`, `maestoso`,
`tutti` are orchestral colour presets for quick ensemble changes.

**Progressive Crescendo** — Instruments enter as the kinetics signal rises from
0→1, building from solo to full orchestral texture. The Spectral Narrative
drives the orchestration.

### Harmonic Generation API

**Modifier-Based Context API** — `hContext` is a zero-argument chromatic
default. Filters apply as a composable chain: `invSkip 2 $ consonant $ hcKey
"0#" $ hContext`. Comment out individual lines to fall back to defaults.
`hcPedal "C G?"` adds a pedal tone constraint: required tones must appear
in every chord; tones marked `?` are preferred but relaxed when the pool
would fall below a minimum viable size.

**Modifier-Based Gen API** — `gen` is a bare config value composed with
modifiers: `s <- seek "*" $ cue start $ tonal ctx $ len 4 $ entropy 0.3 $ gen`.
The composer string stays visible at the call site.

**Pattern Launcher Paradigm** — Reusable instrument blocks with transformation,
progression, chord selection, and dynamics. Launch and relaunch through a
session with different progressions and contexts.

**Diagnostic Output** — `gen'` and `gen''` print a bar-by-bar summary of the
generation process alongside the progression. Each step shows the state
transition, candidate pool composition (graph vs fallback counts), movement
class, selected chord name, selection source, gamma index, and the top
alternatives at that posterior root. `gen''` adds verbose transform and
advance traces — pitch-class arithmetic and the full render pipeline for
debugging edge cases. Designed to expose the algorithm's decision-making at
a glance without breaking performance flow.

### Performance

**~500× Faster Generation at Runtime** — A deep-dive into Haskell's native
data types and algorithmic complexity produced a ground-up overhaul of the
generation engine's core data paths. The harmonic context was reparsing text
strings ~690 times per generation step; it now uses a pre-parsed `IntSet` for
O(1) membership. Chord chain construction was O(n²) list append; it is now
constant-time. The random number generator was opening `/dev/urandom` ~4,600
times per 8-chord progression; it is now a single shared handle. The voice
leading solver moved from O(n) list indexing to O(1) with `Data.Vector`. These
improvements compound: generation that once felt sluggish or impractical now
runs immediately.

**400× Faster in Full Orchestral Mode** — The generation engine was completely
rewritten: voicings are pre-computed once at pattern construction time rather
than solved per frame. With 16+ stacked instrument calls, voice leading work
drops from ~800 solver calls per second to 2–3.

**~30× Faster Online Generation** — Wildcard (`"*"`) generation now reads each
edge's pre-aggregated corpus score directly instead of parsing the full
per-composer weights payload: ~115× less allocation and ~30× less time per
step, with byte-identical musical output. This is the default seek mode, so
every online session feels it — especially multi-attempt searches
(`attempt N K`).

### Infrastructure

**Neo4j 5.26 + HTTP Query API** — The database moved from the end-of-life
Neo4j 4.4 to the 5.26 LTS, and the Haskell side moved from the Bolt binary
protocol (whose last maintained Haskell driver spoke a protocol modern servers
no longer accept) to Neo4j's supported HTTP Query API. Same credentials, same
`docker compose up -d neo4j`, one fewer protocol to care about — and the
database ports now bind to localhost only.

**A 14MB Composer Graph** — The published corpus artefact shrank from a
projected ~350MB to 14MB: 99% of the stored weight entries were zeros (every
edge carried every composer), and dropping them is provably score-neutral —
verified end-to-end with zero drift across every composer blend tested. Fetch
the pre-built graph from the `corpus-v1` release and load it with one command.

### Testing

**Comprehensive Test Suite** — V3 ships with a 13-module HSpec and QuickCheck
test suite covering the full library: Z₁₂ pitch-class algebra, chord naming,
progression monoid laws, filter and overtone constraints, dissonance scoring,
voice leading costs, composer weight parsing, probabilistic selection, the
generation engine, the TidalCycles bridge, groove interface, and form/kinetics
framework. Property-based tests verify algebraic invariants across arbitrary
inputs — pitch wrap, transposition, voice leading cost bounds. The suite runs
on every change and provides a stable foundation for ongoing development.

__________________________________________________________________________________

## Version 2.0.0 has arrived! (2022)

Version 2.0.0 takes the algorithm out of the terminal and into the concert
hall or studio. Two architectural changes make this possible:

The in-memory Markov tables have been replaced by a Neo4j graph database as a
persistent backend. Cadence transitions from the Yale Classical Archives Corpus
are stored as transposition-invariant zero-form nodes — fast enough for
adjacency-based traversal in an interpreted environment that the algorithm can
now run inside TidalCycles without interrupting the performance. The graph is
populated once from the corpus CSV data and queried at pattern time.

The initial TidalCycles interface allows The Harmonic Algorithm to be
interacted with during a live session. Generative functions, the launcher,
and performance interfaces allow generated progressions to be patterned and
transformed in real time — chords becoming musical patterns that can be
manipulated, layered, and interracted with within a TidalCycles setup.

## Version 1.1.1

More intelligent naming logic with regard to slash chord notation.
Removed some system specific path dependencies.

## Version 1.1.0

Version 1.1.0 makes a few refinements to the codebase as well as introducing
a new feature -- Random Sequences!

Random sequences allow the performer/composer to traverse deterministic space
(move through musical cadences!) at a much faster rate and give a 'higher up'
viewpoint to the character and nature of harmonic motion in a given musical
context. The performer/composer can then 'jump in' to any point of the
generated sequence and move through musical space in 'blocks' of harmony.

__________________________________________________________________________________

## Version 1.0.0 is complete! (2018)

The Harmonic Algorithm 1.0.0 implements a generation, filtering and
exploration algorithm for triadic musical data, with a focus on composing
with the overtones of an instrument and scope for use in traditional
composition, instrumental study or even live performance.

This functionality is augmented by a conceptually complete Markov Chain
Machine Learning implementation, trained on Bach Chorale harmonisation data
retrieved from the UCI Machine Learning Repository (Dua, D., Karra Taniskidou,
E., 2017 http://archive.ics.uci.edu/ml).

In version 1.0.0 of The Harmonic Algorithm, a command line interface is
provided for interaction with the underlying musical and numerical algorithms.
