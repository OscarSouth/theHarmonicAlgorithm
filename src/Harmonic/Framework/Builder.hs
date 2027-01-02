-- |
-- Module      : Harmonic.Framework.Builder
-- Description : Generative engine for harmonic progressions: the modifier chain and its four families
--
-- This module implements the main generation loop that connects:
--
--   * R (Rules): HarmonicContext constraints via Filter module
--   * E (Evaluation): Database-derived composer probabilities + dissonance
--   * T (Traversal): gamma-distributed sampling over the graph walk
--
-- == Academic Lineage
--
-- /Data Science In The Creative Process/ (South, 2018): Wiggins' Creative
-- Systems Framework \<R,T,E\> as the architectural blueprint. The Builder
-- orchestrates the R→E→T pipeline where R constrains the search space,
-- E scores candidates via database-derived probabilities, and T selects
-- via gamma-distributed probabilistic traversal.
--
-- == Generation Interface
--
-- A generation is a chain of modifiers ending in a generator, and returns a
-- 'Harmonic.Rules.Types.ProgressionContext.ProgressionContext':
--
-- @
--   s <- seek "bach:60 debussy:40" $ tonal ctx $ entropy 0.4 $ len 8 $ gen
-- @
--
-- Four families share the chain: 'gen' (triads from the classical graph),
-- 'genE' (polytonal: a 'gen' foundation with two partner triad chains),
-- 'genP' and its aliases 'genI' to 'genXI' (the octatripentatonic strata
-- walk), and 'genJ' (the jazz graph). 'genFrom' regenerates a range of
-- bars of a context in its own family, and 'attempt' ranks several
-- generations and keeps the best.
--
-- === Verbosity
--
-- Every generator has three forms of one type, so the level changes without
-- the surrounding code changing:
--
-- [@gen@] prints the chord grid.
--
-- [@gen'@] adds, for each step, the prior and chosen cadence, the sizes of
--   the graph and fallback pools, the candidates the choice was drawn from,
--   where the chosen one came from, and its chord name.
--
-- [@gen''@] adds the score of each candidate, the root arithmetic of each
--   advance, and under 'attempt' the scoreboard. The render pipeline of each
--   chord (intervals, transposition, zero form, naming) is printed by the
--   positional 'genVerbose'.
--
-- === Positional functions
--
-- 'genSilent', 'genStandard' and 'genVerbose' take the same five arguments
-- in order (start, length, composers, entropy, context) and return a bare
-- 'Harmonic.Rules.Types.Progression.Progression'. @generate'@ and
-- @generate''@ return the progression with its 'GenerationDiagnostics', for
-- code that reads a trace where the others print it.
--
-- == Score Composition Details
--
-- Fallback candidates are scored using the formula:
--
-- @
--   chordDiss     = Hindemith vertical dissonance (6-50 range)
--   motionDiss    = Root motion dissonance (1-6 range, vector-based)
--   gammaDraw     = Entropy-based random perturbation (~0-5, shape=1.01)
--
--   badness = chordDiss × motionDiss × (gammaDraw + 1)
--   score = 10000 - badness
-- @
--
-- The multiplicative formula spreads scores organically without artificial limits.
-- Full 660-candidate pool (12 roots × C(11,2) pairs) ensures maximum variety.
--
-- The database is treated as abstract\/pitch-agnostic. Root notes are
-- computed at runtime based on movement intervals from a user-defined
-- starting CadenceState.
--
-- == Filter Notation
--
-- === Overtones\/Pitch Set Filter
-- * Fundamental pitches (derives overtones): @"E A D G"@ (bass tuning)
-- * Individual pitches with prime: @"E'"@ @"A'"@ @"A#'"@
-- * Combined: @"G E' A' A#'"@ (G overtones + E, A, A# pitches)
-- * Wildcard: @"*"@ (all pitches)
--
-- === Tonality (Key) Filter
-- * Numbered key signature (a major scale): @"0#"@ (C major), @"2#"@ (D major), @"4b"@ (Ab major)
-- * Note name (that single pitch, not a key): @"C"@, @"Bb"@
-- * Wildcard: @"*"@ (no key filtering)
--
-- === Root Notes Filter
-- * Pitches: @"E F# G"@
-- * Numbered key signature: @"1b"@ (the roots of F major), @"2#"@ (of D major)
-- * Wildcard: @"*"@ (all roots)

module Harmonic.Framework.Builder
  ( -- * Modifier-Based Generation API
    gen
  , gen'
  , gen''
  , genGrid
  , genGrid'
  , genGrid''
  , genFrom
  , genFrom'
  , genFrom''

    -- * genE Paradigm (polytonal)
  , genE
  , genE'
  , genE''

    -- * genJ Paradigm (jazz Change graph)
  , genJ, genJ', genJ''
  , steer

    -- * genP Paradigm (strata-first)
  , genP
  , genP'
  , genP''
  , genI,   genII,   genIII,   genIV,   genV,   genVI,   genVII,   genVIII,   genIX,   genX,   genXI
  , genI',  genII',  genIII',  genIV',  genV',  genVI',  genVII',  genVIII',  genIX',  genX',  genXI'
  , genI'', genII'', genIII'', genIV'', genV'', genVI'', genVII'', genVIII'', genIX'', genX'', genXI''

    -- * Generation Modifiers
  , cue
  , len
  , seek
  , entropy
  , tonal
  , relStrata
  , absStrata
  , sameBoost
  , flipBoost
  , triBoost
  , attempt
  , viability

    -- * Generation Configuration
  , GenConfig(..)
  , GenMode(..)
  , Verbosity(..)
  , defaultGenConfig
  , execGenConfig
  , execGenConfigPC

    -- * Positional Generation with Diagnostics
  , generate'
  , generate''

    -- * Unified Positional Interface
  , genSilent
  , genStandard
  , genVerbose
  , printDiagnostics

    -- * Diagnostics Types
  , StepDiagnostic(..)
  , GenerationDiagnostics(..)
  , TransformTrace(..)
  , AdvanceTrace(..)

    -- * Harmonic Context (R constraints)
  , HarmonicContext(..)
  , harmonicContext
  , hContext

    -- * Context Modifiers
  , Drift(..)
  , hcOvertones
  , hcKey
  , hcRoots
  , dissonant
  , consonant
  , invSkip
  , hcPedal
  , hcTristrata

    -- * Internal functions (exposed for testing)
  , parseComposersWithOrder
  , makePortmanteau
  , extractByPosition
  , takeFromBeginning
  , takeFromEnd
  , takeFromMiddle
  , freezeCue
  , cueEscape
  ) where

import           Harmonic.Database (connectNeo4jLive, runDb)
import qualified Data.Text as T
import           Control.Monad (forM_, when)
import qualified Harmonic.Evaluation.Database.Query as Q
import           Data.List (intercalate)
import           System.Random.MWC (createSystemRandom)

import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as P
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import qualified Harmonic.Evaluation.Scoring.Progression as PS
import           Harmonic.Evaluation.Analysis.KeyArea (chordscale)
import           Harmonic.Rules.Constraints.Filter (parseTuningNamed)
import           Harmonic.Rules.Constraints.Overtone (formatOvertoneAnnotationPipe)
import           Data.Foldable (toList)
import           Data.List (nub)
import qualified Data.IntSet as IntSet
import qualified Data.Sequence as Seq

-- Sub-module imports
import           Harmonic.Framework.Builder.Types
import           Harmonic.Framework.Builder.Portmanteau
import           Harmonic.Framework.Builder.Diagnostics
import           Harmonic.Framework.Builder.Core
import           Harmonic.Framework.Builder.Modifiers
import           Harmonic.Framework.Builder.StrataGen (runStrataGen, runStrataGenFrom, strataStartCue)
import           Harmonic.Framework.Builder.JazzGen (runJazzGen, runJazzGenFrom, jazzGuardSeek, jazzStartCue)
import           Harmonic.Framework.Builder.PolyGen (runPolyGen, runPolyGenFrom)

-------------------------------------------------------------------------------
-- Mode Display
-------------------------------------------------------------------------------

-- |Format the generation mode line for diagnostic output headers.
-- Shows offline status or the distinct composer names used for online generation.
composerModeStr :: String -> String
composerModeStr s
  | Q.isOfflineSeek (T.pack s) = "Mode: offline (fallback only — no graph)"
  | null names                 = "Mode: online (composers: all)"
  | otherwise               = "Mode: online (composers: " ++ names ++ ")"
  where
    names = intercalate ", " (map (T.unpack . fst) (parseComposersWithOrder (T.pack s)))

-------------------------------------------------------------------------------
-- Generation with Diagnostics (Verbosity 1)
-------------------------------------------------------------------------------

-- |Generate a progression returning both result and diagnostics (internal).
--
-- This is the core internal function that generates progressions and collects
-- standard-level diagnostics (per-step candidate pools, selections, rendered chords).
--
-- For most users, use the unified interface instead:
--   * 'genSilent' - for silent generation
--   * 'genStandard' - for standard diagnostics
--   * 'genVerbose' - for verbose diagnostics
generate' :: H.CadenceState -> Int -> String -> Double -> HarmonicContext
          -> IO (Prog.Progression, GenerationDiagnostics)
generate' start nBars composerStr ent ctx =
  genWithV (Just 1) start nBars composerStr ent ctx

-- |Per-step Standard renderer. Emits the
-- compact summary + per-step lines, terminated by the trailing ━ rule.
-- Does NOT print the final header + grid; callers do that.
-- The first argument maps a trace position (1 = the starting\/seed row,
-- 2.. = walked bars) to its displayed bar number — identity ('show') for
-- fresh generation; regen paths map positions onto SOURCE bar numbers so
-- the trace rows line up with the printed full grid.
renderStandardSteps :: (Int -> String) -> String -> HarmonicContext -> GenerationDiagnostics -> IO ()
renderStandardSteps barLabel composerStr ctx diag = do
  let tuningNames = parseTuningNamed (_hcOvertones ctx)
      hasAnnotation = not (null tuningNames)
      allStates = toList (Prog.unProgression (gdProgression diag))
      annotateState cs =
        let rootPC = P.unPitchClass (P.pitchClass (H.stateCadenceRoot cs))
            intervals = map P.unPitchClass (H.cadenceIntervals (H.stateCadence cs))
            absPitches = map (\i -> (i + rootPC) `mod` 12) intervals
            spelling = H.stateSpelling cs
            pcName pc = show (H.enharmonicFunc spelling (P.mkPitchClass pc))
        in formatOvertoneAnnotationPipe tuningNames absPitches pcName

  putStrLn ""
  putStrLn $ "Generation: " ++ gdStartRoot diag ++ " " ++ gdStartCadence diag
             ++ " → " ++ show (gdActualLen diag) ++ " chords (ent " ++ show (gdEntropy diag) ++ ")"
  putStrLn $ composerModeStr composerStr
  putStrLn "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

  let bar1Suffix = case allStates of
        (a0 : _) | hasAnnotation ->
          let ann = annotateState a0
          in if null ann then "" else "  " ++ ann
        _ -> ""
  putStrLn $ "  " ++ barLabel 1 ++ ": " ++ gdStartRoot diag ++ " " ++ gdStartCadence diag
             ++ " [starting state]" ++ bar1Suffix
  putStrLn ""

  forM_ (gdSteps diag) $ \step -> do
    let barNum = sdStepNumber step + 1
        stateInfo = sdPriorRoot step ++ " → " ++ sdPosteriorRoot step
        poolInfo = "[" ++ show (sdGraphCount step) ++ "G/"
                   ++ show (sdFallbackCount step) ++ "F]"
        mvmt = sdSelectedDbMovement step
        chord = case sdRenderedChord step of
                  Just c -> c
                  Nothing -> sdPosteriorRoot step
        src = "[" ++ sdSelectedFrom step ++ "]"
        selIdx = "γ=" ++ show (sdGammaIndex step)

    let overtoneSuffix =
          if hasAnnotation
          then let stateIdx = barNum - 1
               in if stateIdx >= 0 && stateIdx < length allStates
                  then let ann = annotateState (allStates !! stateIdx)
                       in if null ann then "" else "  " ++ ann
                  else ""
          else ""

    putStrLn $ "  " ++ barLabel barNum ++ ": " ++ stateInfo ++ "  " ++ poolInfo
               ++ "  " ++ mvmt ++ " → " ++ chord ++ "  " ++ src ++ " " ++ selIdx
               ++ overtoneSuffix

    -- Each candidate is named as the chord it would have been, spelled
    -- the way the bar that was chosen is spelled.
    let spell = case drop (barNum - 1) allStates of
          (st : _) -> H.enharmonicFunc (H.stateSpelling st)
          []       -> P.flat
        renderCandidateName name =
          case renderCandidate spell (sdPriorFrameRootPC step) name of
            Just renderedName -> renderedName
            Nothing -> name

    let topCands = if sdSelectedFrom step == "graph"
                   then take 6 (sdGraphTop6 step)
                   else take 6 [(n, s) | (n, s, _, _, _) <- sdFallbackTop6 step]

    when (not (null topCands)) $ do
      let candNames = [renderCandidateName name | (name, _) <- topCands]
          candStr = intercalate " | " candNames
      putStrLn $ "     Candidates: " ++ candStr


    putStrLn ""

  putStrLn "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

-- |Shared body of the diagnostic-collecting generators, with the level as
-- an argument: @Nothing@ collects no per-step diagnostics at all (the
-- Silent path — skips the per-step trace construction entirely),
-- @Just 1@ Standard, @Just 2@ Verbose (full transform\/advance traces).
genWithV :: Maybe Int -> H.CadenceState -> Int -> String -> Double -> HarmonicContext
         -> IO (Prog.Progression, GenerationDiagnostics)
genWithV mLevel start nBars composerStr ent context = do
  source <- sourceFor (T.pack composerStr)
  genWithSource source mLevel start nBars ent context

-- |'genWithV' over a source already open: the walk of one attempt among
-- several that share it.
genWithSource :: TransitionSource -> Maybe Int -> H.CadenceState -> Int -> Double -> HarmonicContext
              -> IO (Prog.Progression, GenerationDiagnostics)
genWithSource source mLevel start nBars ent context = do
  let pctx = parseContextOnce context
  rng <- createSystemRandom
  (chain, stepDiags) <- buildChainWith source rng mLevel ent (const pctx) start (nBars - 1)
  let prog = Prog.fromCadenceStates chain
      diag = GenerationDiagnostics
        { gdStartCadence = show (H.stateCadence start)
        , gdStartRoot = show (H.stateCadenceRoot start)
        , gdRequestedLen = nBars
        , gdActualLen = Prog.progLength prog
        , gdEntropy = ent
        , gdSteps = stepDiags
        , gdProgression = prog
        , gdJazzTrace = []
        , gdNotes     = []
        }
  pure (prog, diag)

-------------------------------------------------------------------------------
-- Generation with Maximum Diagnostics (Verbosity 2)
-------------------------------------------------------------------------------

-- |Generate a progression with maximum diagnostic traces (internal).
--
-- Like 'generate\'' but populates full transform and advance traces for debugging.
-- This function collects:
--   * All standard diagnostics (per-step candidate pools, selections)
--   * Full transform traces (DB intervals, transposition, normalization, zero-form)
--   * Full advance traces (root motion PC arithmetic, enharmonic spelling)
--
-- This is SLOWER than 'generate\'' due to extra tracing computation.
-- Use only for debugging chord name discrepancies or voice leading issues.
generate'' :: H.CadenceState -> Int -> String -> Double -> HarmonicContext
           -> IO (Prog.Progression, GenerationDiagnostics)
generate'' start nBars composerStr ent ctx =
  genWithV (Just 2) start nBars composerStr ent ctx

-- |Per-step Verbose renderer. Emits the
-- verbose summary + per-step trace, terminated by the trailing ━ rule.
-- Does NOT print the final header + grid; callers do that.
-- First argument as in 'renderStandardSteps': trace position → displayed
-- bar number.
renderVerboseSteps :: (Int -> String) -> String -> GenerationDiagnostics -> IO ()
renderVerboseSteps barLabel composerStr diag = do
  putStrLn ""
  putStrLn $ "Verbose Generation: " ++ gdStartRoot diag ++ " " ++ gdStartCadence diag
             ++ " → " ++ show (gdActualLen diag) ++ " chords (ent " ++ show (gdEntropy diag) ++ ")"
  putStrLn $ composerModeStr composerStr
  putStrLn "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

  putStrLn $ "STEP " ++ barLabel 1 ++ ": " ++ gdStartRoot diag ++ " " ++ gdStartCadence diag ++ " [starting state]"
  putStrLn ""

  forM_ (gdSteps diag) $ \step -> do
    let barNum = sdStepNumber step + 1
        mvmt = sdSelectedDbMovement step
        chord = case sdRenderedChord step of
                  Just c -> c
                  Nothing -> sdPosteriorRoot step
        src = "[" ++ sdSelectedFrom step ++ "]"
        selIdx = "(γ=" ++ show (sdGammaIndex step) ++ "/" ++ show (sdPoolSize step) ++ ")"

    putStrLn $ "STEP " ++ barLabel barNum ++ ": " ++ sdPriorRoot step ++ " → "
               ++ sdPosteriorRoot step ++ "  " ++ mvmt ++ " → " ++ chord ++ " " ++ src ++ " " ++ selIdx

    putStrLn $ "  Pool: " ++ show (sdGraphCount step) ++ " graph, "
               ++ show (sdFallbackCount step) ++ " fallback"

    when (sdSelectedFrom step == "graph" && not (null (sdGraphTop6 step))) $ do
      putStrLn "  Top graph:"
      forM_ (take 6 (sdGraphTop6 step)) $ \(name, conf) -> do
        putStrLn $ "    " ++ name ++ " (" ++ show conf ++ ")"

    when (sdSelectedFrom step == "fallback" && not (null (sdFallbackTop6 step))) $ do
      putStrLn "  Top fallback:"
      forM_ (take 6 (sdFallbackTop6 step)) $ \(name, score, chordD, motionD, gammaD) -> do
        putStrLn $ "    " ++ name ++ " (" ++ show score
                   ++ ", c=" ++ show chordD
                   ++ ", m=" ++ show motionD
                   ++ ", γ=" ++ show gammaD ++ ")"
    case sdAdvanceTrace step of
      Just at -> do
        putStrLn $ "  Advance: " ++ atCurrentRoot at ++ " (" ++ show (atCurrentRootPC at) ++ ")"
                   ++ " + " ++ show (atMovementInterval at) ++ " → "
                   ++ atNewRoot at ++ " (" ++ show (atNewRootPC at) ++ ")"
                   ++ (if atNewBassPC at == atNewRootPC at then ""
                       else ", over " ++ atNewBass at ++ " (" ++ show (atNewBassPC at) ++ ")")
      Nothing -> return ()

    putStrLn ""

  putStrLn "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

-------------------------------------------------------------------------------
-- Unified Interface
-------------------------------------------------------------------------------

-- |Generate a progression with NO diagnostic output (verbosity 0 - silent mode).
genSilent :: H.CadenceState -> Int -> String -> Double -> HarmonicContext -> IO Prog.Progression
genSilent start nBars composerStr ent ctx =
  fst <$> genWithV Nothing start nBars composerStr ent ctx

-- |Generate a progression with STANDARD diagnostic output (verbosity 1).
genStandard :: H.CadenceState -> Int -> String -> Double -> HarmonicContext -> IO Prog.Progression
genStandard start nBars composerStr ent ctx = do
  (prog, diag) <- generate' start nBars composerStr ent ctx
  printDiagnostics 1 diag
  pure prog

-- |Generate a progression with VERBOSE diagnostic output (verbosity 2).
genVerbose :: H.CadenceState -> Int -> String -> Double -> HarmonicContext -> IO Prog.Progression
genVerbose start nBars composerStr ent ctx = do
  (prog, diag) <- generate'' start nBars composerStr ent ctx
  printDiagnostics 2 diag
  pure prog

-------------------------------------------------------------------------------
-- Modifier-Based Generation API
-------------------------------------------------------------------------------

-- |Execute a 'GenConfig', producing a progression.
--
-- Progression-typed view of 'execGenConfigPC': one dispatcher and one
-- emission path for every family, and the attempt loop ('_gcMaxAttempts')
-- is honoured rather than silently ignored.
execGenConfig :: GenConfig -> IO Prog.Progression
execGenConfig gc = PC.triadLayer <$> execGenConfigPC gc

-- |Compute-only variant of 'execGenConfig'. Returns the progression and
-- its diagnostics without printing anything. Used by 'singlePassExecPCWithDiag'
-- and by @generateBest@ inside the K-attempt loop so per-attempt output
-- can be suppressed and only the winner's emitted.
execGenConfigWithDiag :: GenConfig -> IO (Prog.Progression, GenerationDiagnostics)
execGenConfigWithDiag gc = do
  start <- case _gcMode gc of
    Fresh    | not (_gcCueExplicit gc) -> tonalStartCue gc
    GridMode | not (_gcCueExplicit gc) -> tonalStartCue gc
    _                                  -> _gcCue gc
  case _gcMode gc of
    JazzMode -> error "unreachable: JazzMode dispatches to runJazzGen before this case"
    FromProgJ {} -> error "unreachable: FromProgJ dispatches to runJazzGenFrom before this case"
    PolyMode -> error "unreachable: PolyMode dispatches to runPolyGen before this case"
    FromProgPoly {} -> error "unreachable: FromProgPoly dispatches to runPolyGenFrom before this case"

    Fresh -> do
      source <- walkSource gc
      genWithSource source (diagLevelOf (_gcVerbosity gc)) start (_gcLen gc)
                    (_gcEntropy gc) (_gcTonal gc)

    GridMode -> do
      let grid = Prog.fromCadenceStates (replicate (_gcLen gc) start)
          diag = GenerationDiagnostics
            { gdStartCadence = show (H.stateCadence start)
            , gdStartRoot    = show (H.stateCadenceRoot start)
            , gdRequestedLen = _gcLen gc
            , gdActualLen    = Prog.progLength grid
            , gdEntropy      = _gcEntropy gc
            , gdSteps        = []
            , gdProgression  = grid
            , gdJazzTrace    = []
            , gdNotes        = []
            }
      pure (grid, diag)

    FromProg srcProg s _e -> do
      -- Regeneration walks triads. A uniform 4-note source (hand-built
      -- lead' material) keeps its untouched bars; the regenerated range
      -- comes back triadic — the walk seeds from the bar's most-consonant
      -- embedded triad — announced in the run's notes, so the downgrade is
      -- never silent and a run of attempts says it once, for its winner.
      let srcSizes = [ length (H.cadenceIntervals (H.stateCadence cs))
                     | cs <- toList (Prog.unProgression srcProg) ]
          srcMixed = length (nub srcSizes) > 1
          srcExtended = not (null srcSizes) && all (>= 4) srcSizes && not srcMixed
          downgrade =
            [ "genFrom: extended source — regenerated bars come back as plain triads (the walk seeds from each bar's most-consonant embedded triad)"
            | srcExtended ] ++
            [ "genFrom: hand-mixed source cardinalities — regenerating as plain triads (regen never amplifies mixing)"
            | srcMixed ]
      -- Generate the cue plus the regenerated bars, drop the cue, splice
      -- into the source over the range those bars cover.
      let (rSize, effE) = Prog.regenRange (Prog.progLength srcProg) s (_gcLen gc)
      source <- walkSource gc
      (fullProg, regenDiag) <- genWithSource source (diagLevelOf (_gcVerbosity gc)) start (rSize + 1)
                                 (_gcEntropy gc) (_gcTonal gc)
      let newChords = drop 1 $ toList $ Prog.unProgression fullProg
          result    = Prog.spliceProgression H.RootMotion srcProg s effE newChords
      pure (result, regenDiag { gdNotes = gdNotes regenDiag ++ downgrade })

    StrataMode _  -> error "unreachable: StrataMode dispatches to runStrataGen before this case"
    FromProgPC {} -> error "unreachable: FromProgPC dispatches to runStrataGenFrom before this case"

-- |Set composer blend and execute. Terminal modifier — produces 'IO'
-- 'PC.ProgressionContext'. Every family returns distinct layers: 'genP'
-- carries curated strata\/mode chroma with 'Just' provenance, 'genE'
-- partner triads, and 'gen'\/'genJ' chordscale-derived pentatonic\/mode
-- layers ('Harmonic.Evaluation.Analysis.KeyArea.chordscale' is applied in
-- the dispatch fallthrough) with @pcProvenance@ 'Nothing'.
--
-- @s <- seek "*" $ gen@
-- @s <- seek "bach:70 debussy:30" $ cue start $ len 4 $ gen@
-- @s <- seek "none" $ cue start $ len 6 $ genVI@
seek :: String -> GenConfig -> IO PC.ProgressionContext
seek s gc = execGenConfigPC gc { _gcSeek = s }

-- |Terminal executor producing a 'PC.ProgressionContext'.
--
-- When @_gcMaxAttempts > 1@, dispatches through @generateBest@ for
-- rank-and-select multi-attempt generation; otherwise runs a single pass.
--
-- The single-pass dispatch reads '_gcMode': 'StrataMode' runs the strata-
-- first traversal producing distinct layers; all other modes fall through
-- to 'execGenConfig' and wrap the resulting triad 'Prog.Progression' via
-- 'PC.fromProgression'.
execGenConfigPC :: GenConfig -> IO PC.ProgressionContext
execGenConfigPC gc
  | _gcMaxAttempts gc > 1 = generateBest gc
  | otherwise             = singlePassExecPC gc

-- |Emit the final progression block — per-step diagnostics (if any) +
-- header + chord grid — under the caller's 'Verbosity' and 'GenMode'.
-- This is the single source of user-visible output for both the single-
-- pass path and the multi-attempt winner.
--
-- For strata modes ('StrataMode', 'FromProgPC') Standard\/Verbose use the
-- 'printStrataDiagnostics' renderer ('printDiagnostics' would mis-render
-- the strata trace). For the triad modes ('Fresh', 'GridMode',
-- 'FromProg') Standard uses 'renderStandardSteps' and Verbose uses
-- 'renderVerboseSteps'.
--
-- The header + grid always reflect the full 'PC.triadLayer pc'. For
-- 'FromProgPC' \/ 'FromProg' that's the spliced result (full source
-- progression with regen bars inserted), not the regen segment alone.
emitFinalised :: GenConfig -> (PC.ProgressionContext, GenerationDiagnostics) -> IO ()
emitFinalised gc (pc, diag) = do
  -- Cue-escapes-R notice (non-fatal). The cue is the human aberration
  -- channel by design and is always honoured; this makes an escape visible
  -- at the moment it happens. Emitted here because emitFinalised runs
  -- exactly once per user invocation (single-pass, or the attempt winner),
  -- and the emitted progression's first state IS the cue actually used —
  -- resolving _gcCue again would re-draw the random default cue. Scope:
  -- Fresh\/GridMode only; the regen modes infer their cue from existing
  -- material, and the strata path has its own containment check.
  -- Every FRESH mode gets the notice: strata's own containment check
  -- covers chroma only (not key/roots), and jazz has no other R report.
  -- A bar 1 drawn for the caller by 'tonalStartCue' takes its root from
  -- the roots filter wherever the key puts it, so that root is no escape.
  let drawnRoot = not (_gcCueExplicit gc)
  case _gcMode gc of
    Fresh        -> emitCueNotice drawnRoot
    GridMode     -> emitCueNotice drawnRoot
    PolyMode     -> emitCueNotice drawnRoot
    JazzMode     -> emitCueNotice False
    StrataMode _ -> emitCueNotice False
    _            -> pure ()
  -- Typo'd filter tokens are named once per invocation — the parsers'
  -- silent-[] convention otherwise turns "hcRoots \"* -Bb'\"" with a bad
  -- token into an unconstrained walk with no signal. Printed at every
  -- verbosity: a wrong constraint is wrong even under Silent.
  mapM_ putStrLn (pcWarnings (parseContextOnce (_gcTonal gc)))
  -- A seek token with no usable weight is named the same way: left out
  -- quietly it would tilt the blend, or widen it to the whole corpus.
  mapM_ putStrLn (snd (Q.parseComposerTokens (T.pack (_gcSeek gc))))
  mapM_ putStrLn (_gcNotes gc)
  mapM_ putStrLn (gdNotes diag)
  let isStrata = case _gcMode gc of
        StrataMode _    -> True
        FromProgPC {}   -> True
        _               -> False
      isJazz = case _gcMode gc of
        JazzMode     -> True
        FromProgJ {} -> True
        _            -> False
      isPoly = case _gcMode gc of
        PolyMode        -> True
        FromProgPoly {} -> True
        _               -> False
  -- Regen traces describe only the regenerated segment (seed + new bars)
  -- while the grid below shows the FULL spliced progression. Mapping
  -- trace positions onto source bar numbers (wrap-aware) lets the reader
  -- line trace rows up with grid bars; position 1 is the seed bar.
  let nBars = Prog.progLength (PC.triadLayer pc)
      regenLabel s k = show (((s - 2 + k - 1) `mod` max 1 nBars) + 1)
      barLabel = case _gcMode gc of
        FromProg _ s _     -> regenLabel s
        FromProgPC _ s _   -> regenLabel s
        FromProgJ _ s _    -> regenLabel s
        FromProgPoly _ s _ -> regenLabel s
        _                  -> show
      regenNote = case _gcMode gc of
        FromProg _ s _ | _gcVerbosity gc /= Silent ->
          putStrLn (regenNoteStr s)
        FromProgPC _ s _ | _gcVerbosity gc /= Silent ->
          putStrLn (regenNoteStr s)
        FromProgJ _ s _ | _gcVerbosity gc /= Silent ->
          putStrLn (regenNoteStr s)
        FromProgPoly _ s _ | _gcVerbosity gc /= Silent ->
          putStrLn (regenNoteStr s)
        _ -> pure ()
      regenNoteStr s =
        let eEff = snd (Prog.regenRange (max 1 nBars) s (_gcLen gc))
        in "regenerated bars " ++ show s ++ ".." ++ show eEff ++ " of "
           ++ show nBars ++ " (trace numbers are source bars; first row is the seed)"
  regenNote
  case _gcVerbosity gc of
    Silent   -> pure ()
    -- genJ renders its trace during generation; the winner's collected
    -- lines are emitted here — exactly once, attempt loop included.
    _ | isJazz -> mapM_ putStrLn (gdJazzTrace diag)
    Standard
      | isStrata  -> printStrataDiagnostics barLabel diag
      | isPoly    -> printPolyDiagnostics barLabel 1 diag
      | otherwise -> renderStandardSteps barLabel (_gcSeek gc) (_gcTonal gc) diag
    Verbose
      | isStrata  -> printStrataDiagnostics barLabel diag
      | isPoly    -> printPolyDiagnostics barLabel 2 diag
      | otherwise -> renderVerboseSteps barLabel (_gcSeek gc) diag
  putStrLn ""
  printHeader (T.pack (_gcSeek gc)) (_gcEntropy gc) (_gcTonal gc)
  print (PC.triadLayer pc)
  -- Polytonal zero-prime shows the combined harmony beside the
  -- foundation: the TSM union is what the three layers sound together.
  when isPoly $ do
    putStrLn "   combined (TSM):"
    print (PC.layer PC.TSM pc)
  putStrLn ""
  where
    emitCueNotice rootFree =
      case Seq.viewl (Prog.unProgression (PC.triadLayer pc)) of
        firstState Seq.:< _ -> mapM_ putStrLn (cueEscape rootFree (_gcTonal gc) firstState)
        Seq.EmptyL          -> pure ()

-- |Single-pass body of 'execGenConfigPC' — used directly when no multi-
-- attempt selection is requested. Thin wrapper that performs pure
-- generation via 'singlePassExecPCWithDiag' then emits the appropriate
-- diagnostics + header + grid via @emitFinalised@.
singlePassExecPC :: GenConfig -> IO PC.ProgressionContext
singlePassExecPC gc = do
  (pc, diag) <- singlePassExecPCWithDiag gc
  emitFinalised gc (pc, diag)
  pure pc

-- |Pure-compute variant of 'singlePassExecPC'. Returns the
-- 'Harmonic.Rules.Types.ProgressionContext.ProgressionContext' and its 'GenerationDiagnostics' without printing
-- anything. Used by the K-attempt loop inside @generateBest@ so per-
-- attempt output is suppressed and only the winner's emitted.
singlePassExecPCWithDiag :: GenConfig -> IO (PC.ProgressionContext, GenerationDiagnostics)
singlePassExecPCWithDiag gc = case _gcMode gc of
  JazzMode             -> runJazzGen gc
  FromProgJ srcPC s e  -> runJazzGenFrom srcPC s e gc
  StrataMode sStart    -> runStrataGen sStart gc
  FromProgPC srcPC s e -> runStrataGenFrom srcPC s e gc
  PolyMode             -> runPolyGen gc
  FromProgPoly srcPC s e -> runPolyGenFrom srcPC s e gc
  _                    -> do
    (prog, diag) <- execGenConfigWithDiag gc
    -- Chordscale annotation: derived S/M layers from the key-area analysis
    -- of the finished progression (identity on empty output).
    pure (chordscale (PC.fromProgression prog), diag)

-- |Generate up to @_gcMaxAttempts@ progressions and return the single
-- highest-scoring one. An attempt is /viable/ iff
-- @psModeValidity >= 1.0@ (structural invariant — walk-generated
-- progressions always pass) AND @totalScore >= _gcViabilityFloor@. The
-- loop stops early once @_gcViableTarget@ viable attempts have been
-- collected, then returns the highest-scoring attempt across the full
-- accumulator (so when zero clear the floor, the best non-viable is
-- still returned).
--
-- When @_gcSeek != "none"@, scoring runs against Neo4j: one shared
-- database connection is opened for the entire K-attempt loop and @psCadenceFav@
-- is populated via 'PS.scoreProgressionOnline' under the user's composer
-- blend. The online-weighted total ('PS.defaultWeights') is then used —
-- cadence-favourability is the dominant axis (0.4).
--
-- When @_gcSeek == "none"@, scoring is fully pure and uses
-- 'PS.defaultWeightsOffline' (cadence-fav weight zeroed, the other three
-- renormalised).
generateBest :: GenConfig -> IO PC.ProgressionContext
generateBest gc0 = do
  -- Immediate user feedback before the K-attempt loop blocks. Tidal's
  -- GHCi stdout is line-buffered, so the newline flushes right away.
  putStrLn "composing .."
  gc <- freezeCue gc0
  let online = not (Q.isOfflineSeek (T.pack (_gcSeek gc)))
      isJazzGc = case _gcMode gc of
        JazzMode        -> True
        FromProgJ {}    -> True
        _               -> False
  (winnerPC, winnerDiag, diags) <-
    if isJazzGc then runJazzBest gc
      else if online then runOnline gc else runOffline gc
  -- All per-attempt printing was suppressed inside the loop (Phase 11
  -- moved every emission into @emitFinalised@). Emit the winner exactly
  -- once, at the caller's verbosity.
  -- An empty winner means every attempt failed structurally (the per-run
  -- explanation — e.g. genP's invalid-cue block — is suppressed inside
  -- the loop); say so rather than printing a bare empty grid.
  when (PC.pcLength winnerPC == 0) $
    putStrLn "⚠ attempt: every attempt produced an empty progression — run the same chain without attempt for the full diagnosis (e.g. an invalid genP cue)"
  -- the cue notice reads whether bar 1 was the caller's or drawn for it
  emitFinalised gc { _gcCueExplicit = _gcCueExplicit gc0 } (winnerPC, winnerDiag)
  -- Verbose + multi-attempt: surface the full scoreboard.
  when (_gcVerbosity gc == Verbose) $
    printAttemptScoreboard (_gcViabilityFloor gc) diags
  pure winnerPC

-- |One cue draw for a whole attempt loop: the K attempts rank K walks
-- from ONE starting chord. Without this, a random default cue re-draws per
-- attempt and the scoreboard compares progressions in different keys.
-- genE's partner chains still redraw per attempt, so the layer pass keeps
-- its per-attempt variety. genP draws its cue from inside its stratum, so
-- the frozen cue has to be drawn the same way or the generator would
-- discard it and redraw per attempt — the very thing freezing prevents.
--
-- A drawn cue is marked as given, so no attempt draws again. A
-- regeneration's cue is already fixed (the bar before the range, or the
-- caller's), and its flag keeps saying which: the jazz walk departs from
-- the two differently.
freezeCue :: GenConfig -> IO GenConfig
freezeCue gc0 = do
  let drawn draw
        | _gcCueExplicit gc0 = _gcCue gc0
        | otherwise          = draw gc0
  (start0, fresh) <- case _gcMode gc0 of
    StrataMode sLbl -> (, True) <$> drawn (strataStartCue sLbl)
    JazzMode        -> (, True) <$> drawn jazzStartCue
    Fresh           -> (, True) <$> drawn tonalStartCue
    GridMode        -> (, True) <$> drawn tonalStartCue
    PolyMode        -> (, True) <$> drawn tonalStartCue
    _               -> (, False) <$> _gcCue gc0
  pure gc0 { _gcCue = pure start0, _gcCueExplicit = _gcCueExplicit gc0 || fresh }

-- |Offline arm of @generateBest@: pure scoring, ranked with
-- 'PS.defaultWeightsOffline'.
runOffline :: GenConfig
           -> IO (PC.ProgressionContext, GenerationDiagnostics, [AttemptDiagnostic])
runOffline gc = attemptLoop (pure . scoreOffline) gc >>= finaliseScored gc
  where
    scoreOffline pc
      | PC.pcFamily pc == PC.FPoly =
          let poly = PS.scorePoly PS.defaultWeightsOffline pc
          in (PS.pyT poly, PS.pyTotal poly, Just poly)
      | otherwise =
          let ps = PS.scoreProgression pc
          in (ps, PS.totalScore PS.defaultWeightsOffline ps, Nothing)

-- |Online arm of @generateBest@. One graph source is opened for the whole
-- K-attempt loop and shared by every attempt's walk and by the scorer:
-- one connection, each node fetched and resolved under the blend once
-- ('memoised'), and a misspelt composer reported once. Scores via
-- 'PS.scoreProgressionOnline'; ranks via 'PS.defaultWeights'.
--
-- If Neo4j is unreachable, opening the source surfaces the error directly
-- — matching the existing generation pipeline's behaviour for the same
-- condition. Users who want to bypass Neo4j entirely opt in via
-- @seek "none"@.
runOnline :: GenConfig
          -> IO (PC.ProgressionContext, GenerationDiagnostics, [AttemptDiagnostic])
runOnline gc = do
  source <- memoised =<< sourceFor (T.pack (_gcSeek gc))
  attemptLoop (scoreOnline source) gc { _gcSource = Just source } >>= finaliseScored gc
  where
    scoreOnline source pc
      | PC.pcFamily pc == PC.FPoly = do
          poly <- PS.scorePolyOnline source PS.defaultWeights pc
          pure (PS.pyT poly, PS.pyTotal poly, Just poly)
      | otherwise = do
          ps <- PS.scoreProgressionOnline source pc
          pure (ps, PS.totalScore PS.defaultWeights ps, Nothing)

-- |Jazz arm of @generateBest@: the same loop, scored via
-- 'PS.scoreProgressionJazz' — the same pure components, with cadence
-- favourability taken from the @Change@ graph under the seek spec's jazz
-- half. Ranked with 'PS.defaultWeights' (the jazz graph is always online;
-- @seek "none"@ was already refused by the walk).
runJazzBest :: GenConfig
            -> IO (PC.ProgressionContext, GenerationDiagnostics, [AttemptDiagnostic])
runJazzBest gc0 = do
  -- Refuse seek "none" BEFORE opening the scoring connection: with the
  -- graph down the user must see the refusal, not a connection error.
  jazzGuardSeek gc0
  pipe  <- connectNeo4jLive
  cache <- PS.newTransitionCache
  -- The split asks the graph about every name, so it is resolved once
  -- here and handed to each attempt's walk and to the scorer alike.
  split <- runDb pipe (Q.resolveSeekSplit (Q.parseComposerWeights (T.pack (_gcSeek gc0))))
  let scoreJazz pc = do
        ps <- runDb pipe (PS.scoreProgressionJazz cache (Q.ssJazz split) pc)
        pure (ps, PS.totalScore PS.defaultWeights ps, Nothing)
  attemptLoop scoreJazz gc0 { _gcSeekSplit = Just split } >>= finaliseScored gc0

-- |The loop every arm shares: generate an attempt (printing nothing),
-- score it, and stop once '_gcViableTarget' attempts are viable or
-- '_gcMaxAttempts' have been made. Diagnostics are collected at the
-- caller's verbosity for the winner's later render.
attemptLoop
  :: (PC.ProgressionContext -> IO (PS.ProgressionScore, Double, Maybe PS.PolyScore))
     -- ^ an attempt's score, its ranked total, and its polytonal breakdown
  -> GenConfig
  -> IO [ScoredAttempt]
attemptLoop score gc = go (0 :: Int) [] (max 1 (_gcMaxAttempts gc))
  where
    target = max 1 (_gcViableTarget gc)
    go _ acc 0 = pure (reverse acc)
    go viableSoFar acc remaining
      | viableSoFar >= target = pure (reverse acc)
      | otherwise = do
          (pc, diag) <- singlePassExecPCWithDiag gc
          (ps, tot, poly) <- score pc
          let isOk  = viableAttempt pc ps && tot >= _gcViabilityFloor gc
              !acc' = keepingLeader gc ((pc, ps, tot, isOk, diag, poly) : acc)
          go (if isOk then viableSoFar + 1 else viableSoFar) acc' (remaining - 1)

-- |Structural half of the viability gate: the mode invariant holds AND
-- the attempt actually produced bars. An invalid 'genP' cue yields an
-- empty progression, which has no edge to measure and so scores neutral on
-- every axis — without the length check it would rank as a viable attempt.
viableAttempt :: PC.ProgressionContext -> PS.ProgressionScore -> Bool
viableAttempt pc ps =
  PS.psModeValidity ps >= 1.0 && Prog.progLength (PC.triadLayer pc) > 0

-- |Inner-loop record: per-attempt (progression, score, totalScore,
-- viability flag, diagnostics). The diagnostics are carried so the
-- winner's per-step trace can be re-emitted at the caller's verbosity
-- without re-running generation. The accumulator is kept in generation
-- order; index is assigned in 'finaliseScored' so the scoreboard
-- reflects the actual trial sequence.
type ScoredAttempt =
  ( PC.ProgressionContext, PS.ProgressionScore, Double, Bool
  , GenerationDiagnostics, Maybe PS.PolyScore )

-- |The attempts so far (newest first), with the per-step diagnostics of
-- every attempt but the one now leading let go. Only the winner's trace
-- is ever rendered, and each step of a trace holds the candidate pools it
-- was drawn from: kept for every attempt, they stay live until the whole
-- loop returns. The leader is chosen exactly as 'finaliseScored' chooses
-- the winner, so the winner's trace is always the one still held.
keepingLeader :: GenConfig -> [ScoredAttempt] -> [ScoredAttempt]
keepingLeader gc acc =
  let inOrder = reverse acc
      leader  = leaderIndex gc inOrder
      light i a@(pc, ps, tot, ok, diag, poly)
        | i == leader = a
        | otherwise   = let !bare = diag { gdSteps = [], gdJazzTrace = [] }
                        in (pc, ps, tot, ok, bare, poly)
      kept = reverse (zipWith light [1 ..] inOrder)
  -- made now, every attempt: a trace is let go when its attempt is rebuilt
  -- without it, not when the list is promised
  in foldr seq () kept `seq` kept

-- |Shared post-loop: builds 'AttemptDiagnostic' values with index +
-- picked flag set on the maximum-totalScore attempt, and returns the
-- picked 'Harmonic.Rules.Types.ProgressionContext.ProgressionContext', its 'GenerationDiagnostics' (for the
-- caller to emit via @emitFinalised@), and the per-attempt diagnostic
-- list (for the scoreboard).
--
-- The loop makes at least one attempt (its limits are at least 1), so
-- the empty case does not arise; a single pass answers it, keeping the
-- function total.
finaliseScored
  :: GenConfig
  -> [ScoredAttempt]
  -> IO (PC.ProgressionContext, GenerationDiagnostics, [AttemptDiagnostic])
finaliseScored gc scored = case scored of
  [] -> do
    (pc, diag) <- singlePassExecPCWithDiag gc
    pure (pc, diag, [])
  xs -> do
    let indexed   = zip [1..] xs
        winnerIdx = leaderIndex gc xs
        (winnerPC, _, _, _, winnerDiag, _) = xs !! (winnerIdx - 1)
        diags = [ AttemptDiagnostic
                    { adIndex  = i
                    , adScore  = ps
                    , adTotal  = tot
                    , adViable = ok
                    , adPicked = i == winnerIdx
                    , adDirViolations = dv
                    , adChords = chordNamesOf (PC.triadLayer pc)
                    , adPoly   = poly
                    }
                | (i, a@(pc, ps, tot, ok, _, poly)) <- indexed
                -- counted now, so the record does not hold the attempt
                , let dv = attemptViolations (parseContextOnce (_gcTonal gc)) gc a
                , dv `seq` True
                ]
    pure (winnerPC, winnerDiag, diags)

-- |How many of an attempt's own steps broke an active rise\/fall spec.
attemptViolations :: ParsedContext -> GenConfig -> ScoredAttempt -> Int
attemptViolations pctx gc (pc, _, _, _, _, _) =
  let triad = PC.triadLayer pc
      -- the bar the walk's first step wrote, and its steps: a
      -- regeneration takes as many as its range holds, which a length
      -- longer than the progression does not add to
      regen s = (s, fst (Prog.regenRange (Prog.progLength triad) s (_gcLen gc)))
      (firstBar, steps) = case _gcMode gc of
        FromProg _ s _     -> regen s
        FromProgPC _ s _   -> regen s
        FromProgJ _ s _    -> regen s
        FromProgPoly _ s _ -> regen s
        _                  -> (2, Prog.progLength triad - 1)
  in directionViolations pctx firstBar steps triad

-- |Which attempt wins, counted from 1 in the order they were made.
-- Direction compliance ranks BEFORE score: an active rise\/fall spec
-- means a walk that held the direction beats a smoother one that
-- surrendered it — K attempts buy rule character, not just polish. With
-- no spec every count is 0 and this is pure score order. Of equals the
-- earliest wins.
leaderIndex :: GenConfig -> [ScoredAttempt] -> Int
leaderIndex gc xs = fst (foldr1 (\x y -> if key x >= key y then x else y) (zip [1 ..] xs))
  where
    pctx = parseContextOnce (_gcTonal gc)
    key (_, a@(_, _, tot, _, _, _)) = (negate (attemptViolations pctx gc a), tot)

-- |Extract a chord-name sequence from a triad-layer 'Harmonic.Rules.Types.Progression.Progression' for
-- the scoreboard's diff column. Mirrors what 'Show Progression'
-- produces per cell, but as a plain list rather than a grid string.
chordNamesOf :: Prog.Progression -> [String]
chordNamesOf prog =
  let cads = toList (Prog.unProgression prog)
      enharms = map (H.enharmonicFunc . H.stateSpelling) cads
  in zipWith Prog.showHarmony enharms cads


-- |Non-fatal notice when the starting state escapes the active R context
-- (key\/overtone containment, allowed roots). The cue is always honoured —
-- 'cue' and the random default cue are the human aberration channel by
-- design — this only makes the escape visible. 'Nothing' when the state
-- sits inside R or when the relevant filters are wildcards. Mirrors
-- 'Harmonic.Framework.Builder.Core.matchesContextWithTarget' with no bass
-- target and no strict containment (its default treatment), so it never
-- flags a state the step filter itself would accept. With the first
-- argument 'True' the state's root is not held to the key\/overtone set:
-- the draw that made it took the root from the roots filter.
cueEscape :: Bool -> HarmonicContext -> H.CadenceState -> Maybe String
cueEscape rootFree ctx start =
  let pctx      = parseContextOnce ctx
      rootPC    = P.unPitchClass (P.pitchClass (H.stateCadenceRoot start))
      intervals = map P.unPitchClass (H.cadenceIntervals (H.stateCadence start))
      absPCs    = [ (i + rootPC) `mod` 12 | i <- intervals ]
      toneOff   = if pcIsKeyWild pctx && pcIsOvertonesWild pctx
                    then []
                    else [ p | p <- nub absPCs
                             , not (rootFree && p == rootPC)
                             , not (IntSet.member p (pcEffectiveOvertones pctx)) ]
      rootOff   = not (pcIsRootsWild pctx)
                  && not (IntSet.member rootPC (pcAllowedBassNotes pctx))
      spelling  = H.inferSpelling absPCs
      enharm    = H.enharmonicFunc spelling
      spellPC p = show (enharm (P.mkPitchClass p))
      parts     = [ "contains " ++ unwords (map spellPC toneOff)
                    ++ " outside the key/overtone set" | not (null toneOff) ]
             ++ [ "root " ++ spellPC rootPC ++ " outside the allowed roots"
                | rootOff ]
  in if null parts then Nothing
     else Just ("⚠ cue escapes R: " ++ intercalate "; " parts ++ "  (" ++ show ctx ++ ")")
