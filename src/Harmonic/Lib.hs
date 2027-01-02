-- |
-- Module      : Harmonic.Lib
-- Description : The single import for live coding with theHarmonicAlgorithm
--
-- = Overview
--
-- One import gives a performance script everything it needs: the generative
-- engine, the music-theory primitives it reasons over, and the TidalCycles
-- bridge that turns its output into sound.
--
-- @import Harmonic.Lib@
--
-- = Quick start
--
-- Generation reads as a chain of modifiers applied to a generator. Each
-- modifier narrows what the engine may choose; the generator at the end of
-- the chain runs the walk:
--
-- @
-- tempo = 87
--
-- ctx = invSkip 1
--     $ hcOvertones \"E A D G\"
--     $ hcKey \"2#\"
--     $ hContext
--
-- start \<- lead \"C maj\"
--
-- s \<- seek \"*\" $ cue start $ tonal ctx $ len 8 $ entropy 0.4 $ attempt 3 12 $ gen
-- @
--
-- 'seek' picks the corpus — @\"*\"@ for all composers, @\"bach\"@ for one,
-- @\"bach:30 debussy:70\"@ for a weighted blend, @\"none\"@ to run offline with
-- no Neo4j. 'attempt' generates several candidates and keeps the best.
--
-- The result is then played by describing a form and handing it to
-- instruments. @rep s 1@ gives each of the progression's bars one bar of
-- time, however many it has; @launch@ (from the boot file) quiets what was
-- playing:
--
-- @
-- do
--   let k = iK tempo [at 0 1 1 s] (rep s 1)
--   mapM_ id [ launch, setbpm tempo
--            , p \"strings\" $ stack
--                [ violin1    T (0,1) k voiceLines flow Soprano
--                , cello      T (0,1) k voiceLines flow Tenor8vb
--                , contrabass T (0,1) k voiceLines grid Bass8vb
--                ]
--            ]
-- @
--
-- = Verbosity
--
-- Every generator has three tiers, marked by the prime suffix — the same
-- convention used throughout the library for tiers and variants:
--
-- * @gen@ — the chord grid only
-- * @gen'@ — per-step musical context and the grid
-- * @gen''@ — full traces, the grid, and the multi-attempt scoreboard
--
-- The tiers have identical types, so switching verbosity never changes the
-- surrounding code. The same holds for @genP@ \/ @genP'@ \/ @genP''@,
-- @genFrom@ \/ @genFrom'@ \/ @genFrom''@, and the Roman numeral aliases.
--
-- Elsewhere a prime marks a variant of the name it follows, and which
-- variant depends on the family:
--
-- * time-unit pairs: unprimed in bars, primed in seconds (@display@ \/
--   @display'@, @mark@ \/ @mark'@)
-- * form nodes: @rh@ \/ @at@ name the unit, and the prime is the Snap
--   transition
-- * instruments: the primed form is the written line (@flute'@ takes a
--   layer, an octave, a dynamic mark, the kinetics and degrees)
-- * voices: @Bass8vb'@ and @Bass8vb''@ are the second and third desks of a
--   divisi
-- * @subKick'@ takes a list in each place and spreads it over the kinetics;
--   @arrange'@ squeezes its pattern into each chord
-- * @isolate'@ keeps what @isolate@ drops
-- * device controls: the primed form takes the device's own numbers
--   (@s1cutoff'@ 0 to 255, where @s1cutoff@ takes 0 to 1)
--
-- = Where to go next
--
-- * "Harmonic.Framework.Builder" — the generation engine and every modifier
-- * "Harmonic.Interface.Tidal.Orchestra" — the 15 orchestral instruments
-- * "Harmonic.Interface.Tidal.Score" — score mode: bar blocks, key degrees, dynamic marks
-- * "Harmonic.Interface.Tidal.Ornament" — score mode: ornament signs over a degree line (@orn@)
-- * "Harmonic.Interface.Tidal.Arranger" — voicing strategies and rearranging
-- * "Harmonic.Interface.Tidal.Form" — form and kinetics
--
-- = Positional functions
--
-- 'genSilent', 'genStandard' and 'genVerbose' take their arguments in
-- order and share one signature, returning a bare @Progression@:
--
-- > genSilent :: CadenceState -> Int -> String -> Double -> HarmonicContext -> IO Progression
--
-- 'initCadenceState' reduces a chord of more than three pitch classes to a
-- triad, and 'lead' builds its state through it; 'lead'' and
-- 'mkCadenceStatePCs' keep every tone.
--

-- = Academic Lineage
--
-- This project originated from three academic documents:
--
-- 1. /The Harmonic Algorithm/ (South, 2016) — MA thesis: exhaustive
--    combinatorial analysis of overtone harmonics on the Electric Contrabass
--    Cittern (EAeGB\/EAeGC tunings) and standard bass (EADG). Charts all
--    3-note overtone combinations over 12 chromatic bass notes.
--
-- 2. /Harmonic Algorithm Reflections/ (South, 2016) — companion reflective
--    document. Contains \"The Parting Glass\" arrangement score and documents
--    technique development including Three Point Playing and Overtone 5
--    discovery.
--
-- 3. /Data Science In The Creative Process/ (South, 2018) — DBS Higher
--    Diploma. Implements the algorithm computationally in Haskell using
--    Wiggins' Creative Systems Framework \<R,T,E\>. Resolves \"Generative
--    Uninspiration\" via Markov model trained on the YCACL Bach chorales.
--
-- = References
--
-- * South, O. (2016). /The Harmonic Algorithm/. MA thesis.
-- * South, O. (2016). /Harmonic Algorithm Reflections/.
-- * South, O. (2018). /Data Science In The Creative Process/. DBS.
-- * Wiggins, G.A. (2006). /A preliminary framework for description, analysis and comparison of creative systems/. Knowledge-Based Systems 19(7). — the R\/T\/E framework and failure taxonomy.
-- * Hindemith, P. (1937). /The Craft of Musical Composition/.
-- * Pastorius, J. (2001). /Modern Electric Bass/. — harmonic vocabulary on bass.
-- * Manring, M. — Hipshot re-tuner technique, multiple D-Tuners.
-- * Bailey, S. & Wooten, V. (1993). /Bass Extremes/. — artificial harmonics.
-- * McLean, A. (2007). /Improvising with Synthesised Vocables/. — TidalCycles origins.

module Harmonic.Lib (
  -- * Primary interface for live coding
  -- | The modifier-based generation API. Each generator comes in three
  -- verbosity tiers, marked by the prime suffix:
  --
  -- * @gen@ — header + grid output
  -- * @gen'@ — compact summary
  -- * @gen''@ — verbose traces
  --
  -- Modifiers compose right-to-left onto a generator:
  --
  -- @s \<- seek "*" $ attempt 3 12 $ entropy 0.4 $ gen@

  -- ** Triadic generation
  gen, gen', gen'',
  genGrid, genGrid', genGrid'', genFrom, genFrom', genFrom'',

  -- ** Chordscale layers (gen \/ genJ)
  -- | gen and genJ contexts carry derived S\/M layers: whole-progression
  -- key-area analysis assigns every bar a key (major, or composite minor)
  -- and realises it as the mode on the bar's root (M, 7 tones) and the
  -- best-fitting anhemitonic pentatonic (S, 5 tones). Automatic at
  -- generation; apply 'chordscale' by hand to 'lead''-built contexts.
  -- 'chordscaleReport' prints the per-bar key \/ form \/ mode \/ pentatonic.
  chordscale,
  renderChordscaleReport, chordscaleReport,

  -- ** The genE paradigm (polytonal)
  -- | Three simultaneous triad progressions from one walk: a foundation
  -- (T) plus two partner chains (S\/M) sharing 2 pitch classes with it per
  -- bar and unioning to 5. Read pairs, the pentad and the pivot tones
  -- through the Layer selectors (TS\/TM\/SM\/TSM\/PT); 'genEReport' prints
  -- every view. See USER_GUIDE, \"Polytonal harmony\", and documents\/POLYTONAL.md.
  genE, genE', genE'',
  polyLayerViews, genEReport,

  -- ** The genJ paradigm (jazz Change graph)
  -- | Generation over the jazz corpus graph: variable-arity leadsheet
  -- harmony (3-6 tones), cued by 'leadJ', walked by the same modifier
  -- chain as every family. See USER_GUIDE, \"Jazz changes\".
  genJ, genJ', genJ'',

  -- ** The genP paradigm (strata-first)
  -- | Three-layer generation (triad \/ strata \/ mode). The roman-numeral
  -- aliases pin the starting tristrata; 'genPReport' prints the per-bar
  -- provenance.
  genP, genP', genP'',
  renderTristrataReport, genPReport,
  genI,   genII,   genIII,   genIV,   genV,   genVI,   genVII,   genVIII,   genIX,   genX,   genXI,
  genI',  genII',  genIII',  genIV',  genV',  genVI',  genVII',  genVIII',  genIX',  genX',  genXI',
  genI'', genII'', genIII'', genIV'', genV'', genVI'', genVII'', genVIII'', genIX'', genX'', genXI'',

  -- ** Running a chain
  -- | 'seek' names the corpus and runs the chain it is given, returning its
  -- @ProgressionContext@ in @IO@, so it stands outermost: @s \<- seek "*" $ len 8 $ gen@.
  seek,

  -- ** Generation modifiers
  cue, len, entropy, tonal,
  relStrata, absStrata,
  sameBoost, flipBoost, triBoost,
  attempt, viability, steer,

  -- ** Generation types
  GenConfig(..), GenMode(..), Verbosity(..),
  defaultGenConfig, execGenConfig, execGenConfigPC,

  -- ** Positional generation
  genSilent, genStandard, genVerbose,

  -- * Context and configuration
  -- | A 'HarmonicContext' constrains what the generator may choose. Build one
  -- by chaining modifiers onto 'hContext':
  --
  -- @ctx = invSkip 1 $ hcOvertones "E A D G" $ hcPedal "E?" $ hContext@
  HarmonicContext(..), harmonicContext, hContext,
  Drift(..), hcOvertones, hcKey, hcRoots, dissonant, consonant, invSkip, hcPedal, hcTristrata,

  -- * Core music types
  module Harmonic.Rules.Types.Pitch,
  module Harmonic.Rules.Types.Harmony,
  module Harmonic.Evaluation.Scoring.Dissonance,
  module Harmonic.Rules.Constraints.Overtone,

  -- ** Voice leading (cyclic DP paradigms)
  voiceLeadingCost, totalCost, cyclicCost,
  voiceMovement, minimalMovement,
  allVoicings, initialCompact,
  solveRoot, solveFlow,

  -- ** Progressions and scales
  module Harmonic.Rules.Types.Progression,
  module Harmonic.Rules.Types.Scale,
  module Harmonic.Rules.Types.ProgressionContext,

  -- * Interactive behaviour
  module Harmonic.Traversal.Probabilistic,

  -- * Overtone palettes and annotation
  parseOvertones, parseTuningNamed,

  -- * Database interface
  module Harmonic.Evaluation.Database.Query,
  connectNeo4j,

  -- * Ingestion pipeline
  -- | Corpus ingestion. Not needed to play — see "Harmonic.Rules.Import.CSV".
  module Harmonic.Rules.Import.CSV,
  module Harmonic.Rules.Import.Transform,

  -- * TidalCycles interface
  -- ** Pattern-level operations
  voiceRange,
  arrange, arrange', parallel, harmonicState, warp, rep, lookupChordAt,
  lookupChord,
  overlapF,
  Tuning, ecbc, composite, harmonics, overtoneMap, overtoneTable,
  compositeSeries, stringPitches, partialOffset,

  -- ** Form and kinetics
  FormNode(..), FormTime(..), Transition(..), Kinetics(..), IK,
  at, at', rh, rh', iK, lK, formK,
  ki, slate, kinPick, withForm, isolate, isolate',
  mark, mark', markbar, marksec, markAt,

  -- ** Arranger functions (voicing paradigms)
  rotate, excerpt, insert, switch, clone, extract,
  transposeP, reverseP, fuse, fuse2, interleave, expandP,
  progOverlap, progOverlapF, progOverlapB,
  grid, flow, lite, literal, root,

  -- ** Explicit progression construction
  fromChords, prog,
  -- ** Save and recall (progressions as paste-able text)
  save, recall, recallE,

  -- ** Groove interface (drums and sub bass)
  subKick, subKick', holdToNext, fund, noteoff,
  son32, son23, rumba32, rumba23, bossa32, bossa23,
  bellpat32, bellpat23,

  -- ** Walking-bass line interface
  lineHarmony,

  -- ** Starting state construction
  lead, lead', leadJ, parseLeadTokens, LeadToken(..),

  -- ** Instruments and orchestra
  module Harmonic.Interface.Tidal.Instruments,
  module Harmonic.Interface.Tidal.Orchestra,
  module Harmonic.Interface.Tidal.Score,
  module Harmonic.Interface.Tidal.Ornament,
  module Harmonic.Interface.Tidal.Utils,
  module Harmonic.Interface.Tidal.Motif,
  module Harmonic.Interface.Tidal.Display,
  module Harmonic.Interface.Tidal.Info,
  module Harmonic.Interface.Tidal.Devices.S1,
  module Harmonic.Interface.Tidal.Devices.P6,
  module Harmonic.Interface.Tidal.Devices.RC10R,
  module Harmonic.Interface.Tidal.Devices.JV1010,
  module Harmonic.Interface.Tidal.Devices.NanoSynth,
  module Harmonic.Interface.Tidal.Devices.Symphonic,
  module Harmonic.Interface.Tidal.Devices.MPCStudio,
  module Harmonic.Config,

  -- * Internal (advanced use only)
  -- | Tuple-returning versions for manual diagnostics extraction.
  generate', generate'',
  printDiagnostics,
  StepDiagnostic(..), GenerationDiagnostics(..),
  TransformTrace(..), AdvanceTrace(..),
) where

-- Phase B: Core Music Types
import Harmonic.Rules.Types.Pitch
-- 'mostConsonant' has replicas in both Harmony and Dissonance, pinned to
-- agreement by the suite. The namer reads the Harmony copy inside its own
-- module; the Dissonance copy keeps the Lib name, so the other is hidden
-- to leave the re-export unambiguous.
import Harmonic.Rules.Types.Harmony hiding (mostConsonant)
import Harmonic.Evaluation.Scoring.Dissonance
import Harmonic.Rules.Constraints.Overtone
import Harmonic.Evaluation.Scoring.VoiceLeading (voiceLeadingCost, totalCost, cyclicCost, voiceMovement, minimalMovement, allVoicings, initialCompact, solveRoot, solveFlow)
import Harmonic.Rules.Types.Progression
import Harmonic.Rules.Types.Scale
-- 'layer' stays behind its module: unqualified it is Tidal's @layer@.
import Harmonic.Rules.Types.ProgressionContext hiding (layer)
-- Phase C: Interactive Behaviour
import Harmonic.Traversal.Probabilistic
import Harmonic.Framework.Builder (
    -- Modifier-based API
    gen, gen', gen'',
    genE, genE', genE'',
    genGrid, genGrid', genGrid'', genFrom, genFrom', genFrom'',
    -- genJ paradigm (jazz Change graph)
    genJ, genJ', genJ'',
    -- genP paradigm (strata-first)
    genP, genP', genP'',
    genI,   genII,   genIII,   genIV,   genV,   genVI,   genVII,   genVIII,   genIX,   genX,   genXI,
    genI',  genII',  genIII',  genIV',  genV',  genVI',  genVII',  genVIII',  genIX',  genX',  genXI',
    genI'', genII'', genIII'', genIV'', genV'', genVI'', genVII'', genVIII'', genIX'', genX'', genXI'',
    cue, len, seek, entropy, tonal,
    relStrata, absStrata,
    sameBoost, flipBoost, triBoost,
    attempt, viability, steer,
    GenConfig(..), GenMode(..), Verbosity(..),
    defaultGenConfig, execGenConfig, execGenConfigPC,
    -- Positional API
    generate', generate'',
    genSilent, genStandard, genVerbose,
    printDiagnostics,
    -- Context & types
    HarmonicContext(..), harmonicContext, hContext,
    Drift(..), hcOvertones, hcKey, hcRoots, dissonant, consonant, invSkip, hcPedal, hcTristrata,
    StepDiagnostic(..), GenerationDiagnostics(..), TransformTrace(..), AdvanceTrace(..)
  )
import Harmonic.Rules.Constraints.Filter (parseOvertones, parseTuningNamed)
import Harmonic.Evaluation.Database.Query
-- Infrastructure (selective imports to avoid conflicts)
import Harmonic.Database (connectNeo4j)
import Harmonic.Rules.Import.CSV
import Harmonic.Rules.Import.Transform
import Harmonic.Interface.Tidal.Bridge (
    voiceRange,
    arrange, arrange', parallel, harmonicState, warp, rep, lookupChordAt,
    lookupChord,
    overlapF,
    Tuning, ecbc, composite, harmonics, overtoneMap, overtoneTable,
    compositeSeries, stringPitches, partialOffset
  )
import Harmonic.Interface.Tidal.Arranger (
    rotate, excerpt, insert, switch, clone, extract,
    transposeP, reverseP, fuse, fuse2, interleave, expandP,
    progOverlap, progOverlapF, progOverlapB,
    grid, flow, lite, literal, root,
    fromChords, prog,
    lead, lead', leadJ, parseLeadTokens, LeadToken(..)
  )
import Harmonic.Interface.Tidal.Groove
  ( subKick, subKick', holdToNext, fund, noteoff
  , son32, son23, rumba32, rumba23, bossa32, bossa23
  , bellpat32, bellpat23 )
import Harmonic.Interface.Tidal.LineHarmony (lineHarmony)
import Harmonic.Interface.Tidal.Form (
    FormNode(..), FormTime(..), Transition(..), Kinetics(..), IK,
    at, at', rh, rh', iK, lK, formK,
    ki, slate, kinPick, withForm, isolate, isolate',
    mark, mark', markbar, marksec, markAt
  )
import Harmonic.Interface.Tidal.Instruments
-- The three names Orchestra exports for its tests stay there: 'clip' is
-- also a Tidal control.
import Harmonic.Interface.Tidal.Orchestra hiding (clip, voiceBase, voiceTier)
import Harmonic.Interface.Tidal.Score
import Harmonic.Interface.Tidal.Ornament
import Harmonic.Interface.Tidal.Utils
import Harmonic.Interface.Tidal.Motif
import Harmonic.Interface.Tidal.Display
import Harmonic.Interface.Tidal.Info
import Harmonic.Interface.Tidal.Devices.S1
import Harmonic.Interface.Tidal.Devices.P6
import Harmonic.Interface.Tidal.Devices.RC10R
import Harmonic.Interface.Tidal.Devices.JV1010
import Harmonic.Interface.Tidal.Devices.NanoSynth
import Harmonic.Interface.Tidal.Devices.Symphonic
import Harmonic.Interface.Tidal.Devices.MPCStudio
import Harmonic.Interface.Tidal.OctatripentatonicT (renderTristrataReport, genPReport)
import Harmonic.Interface.Tidal.PolytonalT (polyLayerViews, genEReport)
import Harmonic.Evaluation.Analysis.KeyArea (chordscale)
import Harmonic.Interface.Tidal.ChordscaleT (renderChordscaleReport, chordscaleReport)
import Harmonic.Interface.Tidal.Recall (save, recall, recallE)
import Harmonic.Config
