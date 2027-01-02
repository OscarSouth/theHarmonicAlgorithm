# Polytonal Framework

Three simultaneous triad progressions from one corpus walk: a foundation
plus two partner chains that share tones with it bar by bar, so any pair
of layers sounds a 4-note structure and all three sound a 5-tone pentad.
The `genE` generation family.

## Theory

### The overlap algebra

Three 3-PC sets with each partner sharing exactly 2 pitch classes with
the foundation admit, by inclusion–exclusion (union = 3 + |triple
intersection| when all pairwise intersections are 2), exactly three
shapes:

| shape | triple ∩ | union | any two layers | all three |
|---|---|---|---|---|
| **common-dyad** | 2 (one dyad in all three) | 5 | 4 tones | 5 tones |
| **base-anchored** | 1 (partners take different foundation dyads) | 5 | T-pairs 4; S+M 5 | 5 tones |
| hub-tone | 1 (three different dyads through one tone) | 4 | 4 tones | 4 tones |

The generator admits the first two — one predicate covers both: each
partner shares exactly 2 tones with the foundation AND the three-way
union is exactly 5 — and excludes hub-tone (it cannot produce five
voices). The traversal chooses freely per bar; neither geometry is
privileged.

### Foundation and partners

The foundation (T layer) is a plain `gen` walk and the only carrier of
R constraints — key, allowed roots, rise/fall direction, drift, pedal,
inversion spacing. It owns the bass whenever it is present. The
partners (S/M layers) are corpus walks of their own: every partner bar
continues from its OWN previous bar's transition list, so each layer is
a plausible progression in its own right, not a memoryless vertical.
Partners honour the harmonic space (key, allowed-roots note set,
overtones) through the same R predicate as the walk, with no bass
target — direction specs and strata machinery never bind them, keeping
the harmonic space unconstrained for the additive layers.

S and M are assigned once, after generation: the chain with the lower
whole-layer dissonance total becomes S (ties — 0–2% of runs — break on
canonical zero-forms, then roots). Per-bar assignment would swap chain
membership at ~45% of bar boundaries and destroy the layer identity the
chains provide.

### Supply

Feasibility is foundation-independent: every one of the 55 triad
zero-forms admits exactly 108 common-dyad and 216 base-anchored partner
pairs from the full space of 220 absolute 3-PC sets. Against the live
classical graph the corpus lists alone supplied jointly valid pairs at
100% of 2,100 measured real steps (zero starvation, 100% chain edge
purity, shallow chosen ranks). Selection relaxes down tiers when a list
runs dry — one side from the space-constrained pure enumeration, then
both, then the unconstrained enumeration floor — so partner selection
is total: under a crushing context the foundation degrades exactly as
`gen` does (absorbing repetition at worst), never the partners.

## Applied — code surface

### Types (`Harmonic.Rules.Types.ProgressionContext`)

- `Family` gains `FPoly`; stamped explicitly by the producer, never
  inferred.
- `Layer = T | S | M | TS | TM | SM | TSM | PT`. Single tags project
  the stored layers; combinations synthesize pointwise pitch-class
  unions per bar rooted on the lowest constituent layer (T before S
  before M — the foundation owns a merged bass); `PT` synthesizes the
  pivot tones all three layers share (a dyad on common-dyad bars, the
  single hub tone on base-anchored bars). Total for every family; on
  gen/genJ the layers are chordscale-derived (S a pentatonic, M a mode —
  [CHORDSCALE.md](CHORDSCALE.md)), and only raw hand-built contexts
  still collapse every selector to the stored progression.

### Generation (`Harmonic.Framework.Builder.PolyGen`)

- `runPolyGen` — foundation walk (byte-identical to `gen`: the same
  chain builder, untouched), then the partner pass: per bar, each
  partner fetches its own transition list, advances candidates from its
  own root, filters to the overlap rules against the foundation bar and
  the harmonic space, and one entropy-scaled gamma draw selects from the
  jointly valid pair pool ranked by summed own-list rank. Bar-0
  partners come from the dissonance-ranked enumeration (a cue has no
  transition list). Cues are exactly three tones; any other cue is
  refused with an error.
- `runPolyGenFrom` — `genFrom` on an `FPoly` source: the foundation
  range regenerates as a `gen` regen; partner chains regenerate over
  it, seeded from the KEPT partner bars before the range, with a
  seam preference that the final regenerated bar can continue onto the
  kept next partner bars as real graph edges. The source's S/M
  labelling is preserved — a partial regen never reorders chains.
- Verbosity: zero prime prints the foundation grid plus the combined
  `TSM` grid; `genE'` adds the per-bar musical table (partners, pair
  structures, pentad, pivot tones); `genE''` adds the selection facts
  (geometry, pool tier and size, own-list ranks) via `PolyDiag` records
  on the step diagnostics (`printPolyDiagnostics`).

### Live-coding helpers (`Harmonic.Interface.Tidal.PolytonalT`)

- `genEReport :: ProgressionContext -> IO ()` — prints every layer view
  a pattern can select (T, S, M, TS, TM, SM, TSM, PT) as progression
  grids; `polyLayerViews` is the pure half.
- Every instrument and `arrange` takes `Layer` as an argument, so the
  combination selectors work everywhere with no signature changes. A
  layer used alone keeps its own roots and bass; the walking bass over
  an `FPoly` context walks the foundation (T) layer.

### Voicing: the layers are harmony, not scales

Every polytonal layer selection is voiced by the caller's `VoiceFunction` —
the cyclic voice-leading DP under `flow` or `grid` — including the `SM` and
`TSM` unions, which are five pitch classes on every bar.

This is deliberate, and it is where genE parts company with the other
families. In `gen`, `genP` and `genJ` the S and M layers are a pentatonic
and a mode: scale forms, which take horizontal treatment (`strataModeFlow`'s
bar-0-grounded lattice, each slot inflecting by accidental as the key
area moves) because vertical
chord-to-chord minimisation is the wrong question to ask of a key
signature. A genE pentad is not a scale form. It is three stacked triads
sounding at once — a polytonal *sonority* — so smooth vertical voice
leading is exactly what it wants. `Bridge.layerForVoicing` excludes `FPoly`
whole for this reason, and `hasBigChroma` correctly declines to reroute a
uniform 5-PC progression.

### Ranking: quality and divergence

`attempt` scores a polytonal walk as three progressions rather than one.
Each layer is scored in its own right and blended — **0.5** foundation,
**0.25** each partner — because the foundation owns the bass and the
harmonic spine while the partners colour it.

A second axis measures **divergence**: how far the three layers stand
apart, averaged over bars, from two readings —

- *geometry* — partners sharing exactly two tones is the common-dyad
  shape; anything else is base-anchored, where S and M sound the full
  pentad against each other. The same test as `pdGeometry`, so the ranked
  number and the printed label cannot disagree;
- *root spread* — summed interval-class distance between the three roots,
  normalised.

Divergence is the purpose of the family, so it competes with quality
rather than breaking ties: `total = 0.6 × quality + 0.4 × divergence`.
The weight was calibrated against the requirement that raising `attempt`'s
K must raise *both* means. At zero weight the selection's divergence
actually falls as K rises — quality alone decides. Measured over two
independent pools of 60 walks, divergence climbs 0.689 → 0.733 → 0.752 for
K = 1 → 4 → 12 at the shipped weight, while quality still climbs 0.128.
`genE''` prints the trade in its own scoreboard columns.

## Cross-references

- `archive/analysis/poly_viability.md` — the consolidated viability
  study (structural/algorithmic; classical graph only), with probes
  `poly_space/pool/seq/edge/chain/roots_probe.hs` and their reports.
- `documents/OCTATRIPENTATONICS.md` — the other three-layer paradigm
  (genP); same container, different layer semantics.
- `test/Harmonic/Framework/PolyGenSpec.hs`: overlap and regen invariants.
- `USER_GUIDE.md` and `live/USER_GUIDE.tidal`: Three layers, Polytonal harmony.

## Status (V3.3.0)

Implemented: `FPoly`, the eight-constructor `Layer`, `PolyGen`
(fresh + regen), `PolyDiag` diagnostics at all three prime levels,
`PolytonalT` reporting, offline (`seek "none"`) operation via the
enumeration floor. The retired 4-note fusion family's machinery
(`quad`, `fuseState`) is removed; hand-built 4-note material (`lead'`)
remains first-class for playing and walking, and regenerates as triads
with a printed notice.

### Per-bar diagnostic shape (`genE''`)

```
    2:         C → F               F maj                   [graph] γ=3
    partners   S C sus2/4no5       M C minadd11no5         pivot C+F
    combined   TS F 6              TM F 7                  SM C madd9/11no5   TSM F 67
    poly       common-dyad         tier list pool 648      ranks S:5 M:10
```

The bar is F major with two partners over it, C D F and C E♭ F. All
three hold C and F, the pivot dyad, and the pairs read as F 6 (T with S)
and F 7 (T with M).
