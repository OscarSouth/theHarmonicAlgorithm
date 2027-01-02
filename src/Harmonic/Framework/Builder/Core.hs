-- |
-- Module      : Harmonic.Framework.Builder.Core
-- Description : Core generation engine for harmonic progressions
--
-- Internal chain building, candidate pool construction, R-constraint filtering,
-- consonance fallback generation, state advancement, and progression conversion.
-- Online vs offline is a 'TransitionSource' argument, not a code path:
-- one chain builder serves every family and both modes.

module Harmonic.Framework.Builder.Core
  ( -- * The transition seam
    TransitionSource
  , offlineSource
  , classicalSource
  , sourceFor
  , walkSource
  , memoised
  , crossOff

    -- * Chain building (one builder, any source)
  , buildChainWith
  , stepChainWith

    -- * Filtering (exposed for testing)
  , matchesContextWithTarget
  , applyDriftFilter
  , triadToCadenceFrom
  , arrivalPitches
  , applyPedalFilter
  , resolveBassDirection

    -- * Context-aware starting cue
  , tonalStartCue
  , rootPositionCue
  , directionViolations
  ) where

import qualified Data.Text as T
import qualified Data.IntSet as IntSet
import           Control.Monad (foldM)
import           Data.List (sortBy, sort, nub, isInfixOf)
import           Data.Foldable (toList)
import           Data.Function (on)
import           Data.Ord (Down(..))
import           System.Random.MWC (GenIO, uniform, uniformR, createSystemRandom)
import qualified System.Random.MWC.Distributions as Dist

import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as P
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Data.Map.Strict as Map
import           Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Set as Set
import           Harmonic.Database (DbConn, runDb, connectNeo4jLive)
import           Harmonic.Evaluation.Database.Query (ComposerWeights)
import qualified Harmonic.Evaluation.Database.Query as Q
import           Harmonic.Traversal.Probabilistic (gammaIndexScaledWith)
import           Harmonic.Rules.Constraints.Filter (nthAbove, nthBelow)
import           Harmonic.Rules.Constraints.Overtone (overtoneSets, possibleTriads)
import           Harmonic.Evaluation.Scoring.Dissonance (dissonanceScore)
import qualified Harmonic.Evaluation.Scoring.Dissonance as D

import           Harmonic.Framework.Builder.Types
import           Harmonic.Framework.Builder.Diagnostics (computeChordTrace)

-------------------------------------------------------------------------------
-- Chain Building (Inside DbActionT)
-------------------------------------------------------------------------------

-- |The no-graph source: every step's pool is the consonance fallback
-- alone. This IS offline mode — nothing else distinguishes it.
offlineSource :: TransitionSource
offlineSource _ = pure []

-- |The classical @Cadence@ graph under a composer blend: the aggregate
-- fast path for the wildcard (empty) blend, the full weights fetch and
-- blend resolution otherwise.
classicalSource :: DbConn -> ComposerWeights -> TransitionSource
classicalSource conn weights key
  | Map.null weights = runDb conn (Q.fetchTransitionsAggregate key)
  | otherwise        = runDb conn (Q.applyComposerBlend weights <$> Q.fetchTransitions key)

-- |Resolve a seek string to its 'TransitionSource': @"none"@ (case-
-- insensitive) is 'offlineSource'; anything else opens the database and
-- blends per 'Q.parseComposerWeights'.
--
-- A named blend is additionally spell-checked against the graph as the
-- walk runs: a name that has not appeared on any fetched edge after a
-- few steps is reported once (a typo'd composer otherwise zeroes its
-- share silently and the walk quietly degrades toward fallback).
sourceFor :: T.Text -> IO TransitionSource
sourceFor seekStr
  | Q.isOfflineSeek seekStr = pure offlineSource
  | otherwise = do
      conn <- connectNeo4jLive
      let blend = Q.parseComposerWeights seekStr
      if Map.null blend
        then pure (classicalSource conn blend)
        else do
          ref <- newIORef (Map.keysSet blend, 0 :: Int)
          pure (spellcheckedSource ref conn blend)

-- Wraps 'classicalSource' with the unseen-name tracker: each fetch
-- crosses off blend names present on any returned edge; after
-- 'spellcheckFetches' fetches, survivors are reported once (weights are
-- sparse per edge, so a single node proves nothing — a few steps of
-- absence is strong evidence of a typo, and the message says which).
spellcheckedSource :: IORef (Set.Set T.Text, Int) -> DbConn -> ComposerWeights -> TransitionSource
spellcheckedSource ref conn blend key = do
  rows <- runDb conn (Q.fetchTransitions key)
  (unseen, n) <- readIORef ref
  if Set.null unseen
    then pure ()
    else do
      let unseen' = crossOff unseen rows
          n'      = n + 1
      if n' >= spellcheckFetches && not (Set.null unseen')
        then do
          putStrLn $ "⚠ seek: " ++ show (map T.unpack (Set.toList unseen'))
                   ++ " matched no composer on any edge of the first "
                   ++ show n' ++ " steps — check the spelling against"
                   ++ " documents/COMPOSERS.md (walk continues; their"
                   ++ " share contributes nothing)"
          writeIORef ref (Set.empty, n')
        else writeIORef ref (unseen', n')
  pure (Q.applyComposerBlend blend rows)

-- |The blend names still unseen after a fetch: those on no returned edge.
-- Edge keys are folded to lower case as the blend's names are, the same
-- fold the scorer applies ('Q.resolveWeights'), so a name the scorer
-- matches is never reported as a typo.
crossOff :: Set.Set T.Text -> [(a, ComposerWeights)] -> Set.Set T.Text
crossOff unseen rows =
  unseen `Set.difference` Set.unions [ Set.map T.toLower (Map.keysSet w) | (_, w) <- rows ]

-- |The source a walk draws on: the one a multi-attempt run opened and
-- shares ('_gcSource'), or one of its own for the seek string.
walkSource :: GenConfig -> IO TransitionSource
walkSource gc = maybe (sourceFor (T.pack (_gcSeek gc))) pure (_gcSource gc)

-- |A source that asks for each key once and answers from memory after.
-- The graph does not change while a generation runs, so the attempts of
-- one run, which start from the same cue under the same filters and meet
-- the same nodes again and again, and the scorer after them, need each
-- node fetched and resolved under the blend only the first time. The
-- memory lasts as long as the source: one run.
memoised :: TransitionSource -> IO TransitionSource
memoised source = do
  seen <- newIORef Map.empty
  pure $ \key -> do
    known <- Map.lookup key <$> readIORef seen
    case known of
      Just transitions -> pure transitions
      Nothing -> do
        transitions <- source key
        modifyIORef' seen (Map.insert key transitions)
        pure transitions

-- Fetches to observe before calling a never-seen blend name a typo.
spellcheckFetches :: Int
spellcheckFetches = 3

-- |Build the cadence chain step by step against any 'TransitionSource'.
--
-- The one chain builder: online\/offline is the source argument, fixed
-- vs per-bar R-context is the supplier argument (@const pctx@ for the
-- plain families; 'Harmonic.Framework.Builder.genP' narrows overtones
-- per bar), diagnostics collection is the verbosity argument (@Nothing@
-- skips construction entirely; @Just 1@ standard, @Just 2@ maximum).
--
-- Algorithm per step: fetch the walk key's transitions from the source
-- (the key is the current state's most-consonant rooted embedded triad —
-- identity for triads, so the walk never silently goes offline on
-- cardinality), then delegate the full R-filter\/scoring\/selection
-- logic to @stepChainBody@ (pool = graph candidates + unlimited
-- consonance fallback).
buildChainWith :: TransitionSource
               -> GenIO                    -- ^ Shared random generator
               -> Maybe Int                -- ^ Diagnostics verbosity (Nothing \/ Just 1 \/ Just 2)
               -> Double                   -- ^ Entropy (>= 0; rank-target dial)
               -> (Int -> ParsedContext)   -- ^ Bar index (1-based) -> R context for that bar
               -> H.CadenceState           -- ^ Starting state
               -> Int                      -- ^ Number of steps to generate
               -> IO ([H.CadenceState], [StepDiagnostic])
buildChainWith source gen mVerbosity ent pctxAt start totalSteps = do
  let initCounter = if H.isInversion (H.stateCadence start) then 0 else 1
  ((_current, revChain, _counter), revDiags) <-
    foldM (\acc i -> stepChainWith source gen mVerbosity ent (pctxAt i) acc i)
          ((start, [start], initCounter), [])
          [1..totalSteps]
  pure (reverse revChain, reverse revDiags)

-- |One step against a 'TransitionSource': fetch, then @stepChainBody@.
stepChainWith :: TransitionSource
              -> GenIO
              -> Maybe Int
              -> Double
              -> ParsedContext
              -> ((H.CadenceState, [H.CadenceState], Int), [StepDiagnostic])
              -> Int
              -> IO ((H.CadenceState, [H.CadenceState], Int), [StepDiagnostic])
stepChainWith source gen mVerbosity ent pctx acc@((current, _, _), _) stepNum = do
  scored <- source (T.pack $ show (H.stateCadence (H.walkTriadState current)))
  stepChainBody gen mVerbosity ent pctx acc stepNum scored


-- |Resolve a 'BassDirectionSpec' into a concrete 'BassDirection' for a
-- single generation step. Returns 'Nothing' when no spec is active, or
-- when the spec's optional @?@ flag caused the coin flip to come up tails.
--
-- Rotation (@BDRotate@) cycles through the choices by @stepNum@ (1-based).
-- Random pick (@BDRandomPick@) samples uniformly from the choices.
resolveBassDirection
  :: GenIO -> Int -> Maybe BassDirectionSpec -> IO (Maybe BassDirection)
resolveBassDirection _   _       Nothing     = pure Nothing
resolveBassDirection gen stepNum (Just spec) = do
  active <- if bdsOptional spec
              then do
                r <- uniform gen :: IO Double
                pure (r < 0.5)
              else pure True
  if not active
    then pure Nothing
    else do
      let cs = bdsChoices spec
      n <- case bdsSelector spec of
        -- bdsChoices is non-empty by parser construction; 1 = the bare
        -- rise/fall default, unreachable here.
        BDFixed      -> pure (case cs of { (c : _) -> c; [] -> 1 })
        BDRotate     -> pure (cs !! ((stepNum - 1) `mod` length cs))
        BDRandomPick -> do
          i <- uniformR (0, length cs - 1) gen
          pure (cs !! i)
      pure $ Just $ case bdsKind spec of
        RiseK -> Rise n
        FallK -> Fall n

-- |Core body for a single chain-building step (plain IO, no database dependency).
--
-- Takes pre-fetched transitions and executes the full filtering\/scoring\/selection logic.
-- Used by 'stepChainWith' for every family and mode (the source argument
-- decides online vs offline).
-- When transitions is empty (offline mode), generation relies entirely on the consonance fallback.
stepChainBody :: GenIO
              -> Maybe Int        -- ^ Nothing = no diagnostics, Just n = verbosity level
              -> Double           -- ^ Entropy [0,1]
              -> ParsedContext
              -> ((H.CadenceState, [H.CadenceState], Int), [StepDiagnostic])
              -> Int
              -> [(H.Cadence, Double)]   -- ^ Pre-scored transitions, sorted desc (empty for offline)
              -> IO ((H.CadenceState, [H.CadenceState], Int), [StepDiagnostic])
stepChainBody gen mVerbosity ent pctx ((current, revChain, nonInvCount), revDiags) stepNum transitions = do
  -- Walk shadow: all stage-1 machinery runs against the current state's
  -- most-consonant rooted embedded triad, so drift comparisons stay
  -- triad-vs-triad and graph keys stay corpus-shaped. Identity for every
  -- <=3-interval state — it bites only when a >3-note bar seeds a walk
  -- (regen of hand-built extended material via 'genFrom').
  let walkCur = H.walkTriadState current
      frame   = pcMovementFrame pctx

  -- Resolve bass direction for this step (may consume randomness for
  -- optional @?@ tokens and for BDRandomPick comma-list selectors)
  mDir <- resolveBassDirection gen stepNum (pcBassDirectionSpec pctx)
  let prevBassPC = P.unPitchClass (P.pitchClass (H.stateCadenceRoot current))
      bassTarget = case mDir of
        Nothing       -> Nothing
        Just (Rise n) -> Just $ nthAbove n prevBassPC (pcAllowedBassNotes pctx)
        Just (Fall n) -> Just $ nthBelow n prevBassPC (pcAllowedBassNotes pctx)

  -- Build candidate pool: graph candidates + consonance fallback
  -- NO POOL SIZE LIMIT - use full 660-candidate fallback generation
  --
  -- The fallback is computed UNCONDITIONALLY every step, by design: that is
  -- what guarantees backfill is always present when graphCount is small
  -- (conditional computation was tried and proved fragile). Online, with a
  -- typical graphCount of 20-60, the fallback segment of the stacked
  -- ranking is effectively unreachable by the gamma draw — the cost is a
  -- ~660-candidate score-and-sort per step, negligible next to the per-step
  -- Neo4j round-trip. Offline the fallback IS the pool. Keep unconditional.
  fallbackAll <- consonanceFallbackParsed gen walkCur pctx
  let unfilteredFallback = [(cad, score) | (cad, score, _, _, _) <- fallbackAll]
      -- The pool an R test leaves. Transitions arrive pre-scored by the
      -- caller (composer blend or the r.confidence aggregate), positive and
      -- sorted highest first, and the filter preserves that order: graph
      -- candidates lead (database priority), the fallback follows, and
      -- drift, inversion spacing and pedal then thin the whole.
      poolUnder keep =
        let graphPart    = filter (keep . fst) transitions
            fallbackPart = filter (keep . fst) unfilteredFallback
            driftedPool  = applyDriftFilter (pcDrift pctx) walkCur (graphPart ++ fallbackPart)
            spacedPool
              | nonInvCount >= pcInversionSpacing pctx = driftedPool
              | otherwise = filter (not . H.isInversion . fst) driftedPool
            prepedalPool = if null spacedPool then driftedPool else spacedPool
        in (graphPart, length fallbackPart, applyPedalFilter pctx walkCur prepedalPool)
      passes target = matchesContextWithTarget target pctx walkCur
      -- A rise or fall whose exact root no candidate reaches gives way in
      -- two stages, the tonal filter kept in both: first the bass still
      -- moves the way the spec asks, by whatever step is on offer; then the
      -- direction is dropped for the step. The middle stage matters: with
      -- direction dropped outright the smoothest candidates repeat the
      -- bass, and a rising or falling line stalls.
      asAsked cad =
        case (mDir, H.toMovement (P.mkPitchClass prevBassPC) (H.arrivalBass frame walkCur cad)) of
          (Just (Fall _), H.Desc _) -> True
          (Just (Rise _), H.Asc _)  -> True
          _                         -> False
      stages = poolUnder (passes bassTarget)
             : [ stage | Just _ <- [bassTarget]
                       , stage <- [ poolUnder (\c -> passes Nothing c && asAsked c)
                                  , poolUnder (passes Nothing) ] ]
      (graphCandidates, fallbackCount, finalPool) =
        case dropWhile (\(_, _, pool) -> null pool) stages of
          (stage : _) -> stage
          []          -> ([], 0, [])
      graphCount = length graphCandidates

  -- Select next cadence using gamma sampling
  if null finalPool
    then do
      -- Absorbing state
      -- made now: left to later, the choice between these two holds every
      -- pool of the step until someone asks
      let !diags = case mVerbosity of
            Nothing -> revDiags
            Just _  ->
              let diag = StepDiagnostic
                    { sdStepNumber = stepNum
                    , sdPriorCadence = show (H.stateCadence current)
                    , sdPriorRoot = show (H.stateCadenceRoot current)
                    , sdPriorRootPC = P.unPitchClass (P.pitchClass (H.stateCadenceRoot current))
                    , sdPriorFrameRootPC = P.unPitchClass (H.frameRoot frame walkCur)
                    , sdSelectedDbIntervals = "N/A"
                    , sdSelectedDbMovement = "N/A"
                    , sdSelectedDbFunctionality = "N/A"
                    , sdGraphCount = 0
                    , sdGraphTop6 = []
                    , sdFallbackCount = 0
                    , sdFallbackTop6 = []
                    , sdPoolSize = 0
                    , sdEntropyUsed = ent
                    , sdGammaIndex = -1
                    , sdSelectedFrom = "none (absorbing)"
                    , sdPosteriorRoot = show (H.stateCadenceRoot current)
                    , sdPosteriorRootPC = P.unPitchClass (P.pitchClass (H.stateCadenceRoot current))
                    , sdRenderedChord = Nothing
                    , sdTransformTrace = Nothing
                    , sdAdvanceTrace = Nothing
                    , sdTristrataIdx = Nothing
                    , sdTristrata = Nothing
                    , sdStrataLabel = Nothing
                    , sdMode = Nothing
                    , sdStrataChroma = Nothing
                    , sdModeChroma = Nothing
                    , sdHarmonicRootPC = Nothing
                    , sdParentKey = Nothing
                    , sdModeResult = Nothing
                    , sdBarSpelling = Nothing
                    , sdPoly = Nothing
                    }
              in diag : revDiags
          -- the chord is held, and a held chord arrives by no motion
          held = current { H.stateCadence = (H.stateCadence current) { H.cadenceMovement = H.Unison } }
      pure ((current, held : revChain, nonInvCount), diags)
    else do
      idx <- gammaIndexScaledWith gen ent (length finalPool)
      let nextCadence = fst (finalPool !! idx)
          (newState, advTrace) = advanceStateTraced frame (pcKeySpelling pctx) walkCur nextCadence
          newCounter = if H.isInversion nextCadence then 0 else nonInvCount + 1

      -- Build diagnostics only when requested;
      -- made now: left to later, the choice between these two holds every
      -- pool of the step until someone asks
      let !diags = case mVerbosity of
            Nothing -> revDiags
            Just verbosity ->
              -- Candidates display: only chords actually present in finalPool
              -- (the list the gamma index sampled), so the trace never shows
              -- a chord that R or the advisory filters excluded this step.
              -- Membership by rendered form — Cadence has no Eq, and equal
              -- shows denote the same sonority. Provenance likewise: a
              -- selection is "graph" iff the chord exists among the graph
              -- candidates (indexing against the pre-filter graphCount
              -- mislabels whenever a soft filter shrank the graph segment).
              let finalShows = map (show . fst) finalPool
                  graphShows = map (show . fst) graphCandidates
                  selectedFrom = if show nextCadence `elem` graphShows
                                   then "graph" else "fallback"
                  graphTop6 = take 6 [(s', conf) | (cad, conf) <- graphCandidates
                                                 , let s' = show cad, s' `elem` finalShows]
                  fallbackTop6' = take 6 [(s', score, cd, md, gd) | (cad, score, cd, md, gd) <- fallbackAll
                                                                  , let s' = show cad, s' `elem` finalShows]
                  (renderedChord, transformTrace) = computeChordTrace verbosity newState
                  priorRoot = H.stateCadenceRoot current
                  priorRootPC = P.unPitchClass (P.pitchClass priorRoot)
                  posteriorRoot = H.stateCadenceRoot newState
                  posteriorRootPC = P.unPitchClass (P.pitchClass posteriorRoot)
                  diag = StepDiagnostic
                    { sdStepNumber = stepNum
                    , sdPriorCadence = show (H.stateCadence current)
                    , sdPriorRoot = show priorRoot
                    , sdPriorRootPC = priorRootPC
                    , sdPriorFrameRootPC = P.unPitchClass (H.frameRoot frame walkCur)
                    , sdSelectedDbIntervals = show (H.cadenceIntervals nextCadence)
                    , sdSelectedDbMovement = show (H.cadenceMovement nextCadence)
                    , sdSelectedDbFunctionality = H.cadenceFunctionality nextCadence
                    , sdGraphCount = graphCount
                    , sdGraphTop6 = graphTop6
                    , sdFallbackCount = fallbackCount
                    , sdFallbackTop6 = fallbackTop6'
                    , sdPoolSize = length finalPool
                    , sdEntropyUsed = ent
                    , sdGammaIndex = idx
                    , sdSelectedFrom = selectedFrom
                    , sdPosteriorRoot = show posteriorRoot
                    , sdPosteriorRootPC = posteriorRootPC
                    , sdRenderedChord = renderedChord
                    , sdTransformTrace = transformTrace
                    , sdAdvanceTrace = if verbosity >= 2 then Just advTrace else Nothing
                    , sdTristrataIdx = Nothing
                    , sdTristrata = Nothing
                    , sdStrataLabel = Nothing
                    , sdMode = Nothing
                    , sdStrataChroma = Nothing
                    , sdModeChroma = Nothing
                    , sdHarmonicRootPC = Nothing
                    , sdParentKey = Nothing
                    , sdModeResult = Nothing
                    , sdBarSpelling = Nothing
                    , sdPoly = Nothing
                    }
              in diag : revDiags

      pure ((newState, newState : revChain, newCounter), diags)

-------------------------------------------------------------------------------
-- Scoring and Selection
-------------------------------------------------------------------------------

-------------------------------------------------------------------------------
-- Consonance Fallback
-------------------------------------------------------------------------------

-- |Generate fallback candidates from the pre-parsed context filters.
--
-- This implements the legacy "constructive generation" pattern:
--   1. Take the effective overtone palette (tuning filtered by key)
--   2. Generate all valid triads from roots × overtones (660 structures with wildcard)
--   3. Compute actual movement from current state to each candidate
--   4. Score with multiplicative formula: (rootMotionDiss × structureDiss × (gammaDraw+1))
--   5. Sort by score (lower badness = higher score)
--
-- Movement computation matches legacy getCadenceOptions which uses:
--   toCadence (transposeCadence enharm rootPC prev, nxt)
-- to derive proper movements from current position to each candidate.
-- This ensures fallback cadences have real movements, enabling subsequent
-- iterations to find graph matches and traverse freely.
--
-- Returns IO [(Cadence, score, chordDiss, motionDiss, gammaDraw)]
consonanceFallbackParsed :: GenIO -> H.CadenceState -> ParsedContext -> IO [(H.Cadence, Double, Double, Double, Double)]
consonanceFallbackParsed gen currentState pctx =
  let effectiveOvertones = IntSet.toList (pcEffectiveOvertones pctx)
      -- No dedup needed: overtoneSets emits distinct nCr combinations per
      -- root and each triad's head is its root, so the list is duplicate-free
      -- by construction.
      triads = concatMap (\r -> overtoneSets 3 [r] effectiveOvertones) effectiveOvertones
  in do
      results <- mapM (\t -> do
                         let cad = triadToCadenceFrom (pcMovementFrame pctx) currentState t
                         (score, cd, md, gd) <- computeFallbackScore gen cad t
                         pure (cad, score, cd, md, gd)
                       ) triads
      pure $ sortBy (compare `on` (\(_, s, _, _, _) -> Down s)) results

-- |Convert a fallback triad (absolute pitch classes, bass FIRST as
-- 'overtoneSets' emits them) to a cadence shaped like a graph node: the
-- intervals in zero form on the bass, the name the corpus stores for that
-- form, and the movement that reaches it from the current state in the
-- walk's frame. Its 'show' is then a real graph key wherever the corpus
-- holds that arrival, so the step after a fallback pick fetches the
-- continuations of the chord that was played.
triadToCadenceFrom :: H.MovementFrame -> H.CadenceState -> [Int] -> H.Cadence
triadToCadenceFrom frame current pitches =
  let bass = P.flat (P.mkPitchClass (case pitches of { (p : _) -> p; [] -> 0 }))
      -- zeroFormPC subtracts the first element and sorts, so don't pre-sort!
      pcs  = H.zeroFormPC (map P.mkPitchClass pitches)
      name = H.corpusFunctionality pcs
      landed = H.CadenceState (H.Cadence name H.Unison pcs) bass H.FlatSpelling
  in H.Cadence name (H.movementBetween frame current landed) pcs

-------------------------------------------------------------------------------
-- Fallback Scoring
-------------------------------------------------------------------------------

-- |Compute multiplicative fallback score with stochastic perturbation.
-- Formula: badness = rootMotionDiss × structureDiss × (gammaDraw + 1)
--          score = 10000 - badness
--
-- Chord dissonance range: 6 (major\/minor triad) to ~50 (dense cluster)
-- Root motion range: 1 (P5\/P4) to 6 (tritone)
-- Gamma draw range: mostly ~0-3, occasionally larger (fixed shape=1.01,
-- near-exponential)
--
-- The multiplicative formula spreads scores organically based on:
--   * Root motion quality (smooth vs rough)
--   * Vertical consonance (simple vs complex)
--   * Stochastic perturbation (via gamma draw)
--
-- The gamma draw is DELIBERATE tie-breaking noise and is independent of
-- '_gcEntropy' by design: the entropy dial acts at selection time
-- ('gammaIndexScaledWith' over the ranked pool), not at scoring time. A
-- consequence to know about: the fallback ranking is stochastic per step
-- even at entropy 0.0, so offline generation retains run-to-run variety at
-- the deterministic end of the dial.
--
-- This prevents score clustering and eliminates the need for pool size limits.
-- Returns IO (finalScore, chordDiss, motionDiss, gammaDraw)
computeFallbackScore :: GenIO -> H.Cadence -> [Int] -> IO (Double, Double, Double, Double)
computeFallbackScore gen cad triad = do
  -- Chord vertical dissonance (raw Hindemith score)
  let chordDiss = fromIntegral (dissonanceScore triad) :: Double

      -- Root motion dissonance (extract interval from Movement)
      interval = extractMovementInterval (H.cadenceMovement cad)
      motionDiss = fromIntegral (D.rootMotionScore interval) :: Double

  -- Draw gamma sample for entropy (minimum entropy: shape=1.01)
  gammaDraw <- Dist.gamma 1.01 1.0 gen

  -- Multiplicative badness: all three factors contribute.
  let badness = chordDiss * motionDiss * (gammaDraw + 1.0)

      -- Final score: 10000 - badness (higher is better)
      finalScore = 10000.0 - badness

  pure (finalScore, chordDiss, motionDiss, gammaDraw)

-- |Extract interval class (0-6) from Movement type.
-- Maps Movement to interval class for rootMotionScore input.
-- Interval class folds intervals larger than tritone to their complement.
extractMovementInterval :: H.Movement -> Int
extractMovementInterval movement = case movement of
  H.Asc pc   -> intervalClassFromPC (P.unPitchClass pc)
  H.Desc pc  -> intervalClassFromPC (P.unPitchClass pc)
  H.Unison   -> 0
  H.Tritone  -> 6
  -- Empty is the missing-movement placeholder; no motion to score.
  H.Empty    -> 0
  where
    intervalClassFromPC semitones =
      let m = semitones `mod` 12
      in if m <= 6 then m else 12 - m

-------------------------------------------------------------------------------
-- Dissonance Drift Filter
-------------------------------------------------------------------------------

-- |Filter the candidate pool by dissonance drift direction.
--
-- * @Dissonant@: keep only candidates with dissonance >= current state's dissonance
-- * @Consonant@: keep only candidates with dissonance <= current state's dissonance
-- * @Free@: no filtering (return pool unchanged)
--
-- Safety fallback: if filtering empties the pool, returns the original
-- unfiltered pool so generation never fails.
applyDriftFilter :: Drift -> H.CadenceState -> [(H.Cadence, a)] -> [(H.Cadence, a)]
applyDriftFilter Free _ pool = pool
applyDriftFilter direction currentState pool =
  let currentDiss = dissonanceScore
        (map P.unPitchClass (H.cadenceIntervals (H.stateCadence currentState)))
      candidateDiss cad = dissonanceScore (map P.unPitchClass (H.cadenceIntervals cad))
      predicate = case direction of
        Dissonant -> \(cad, _) -> candidateDiss cad >= currentDiss
        Consonant -> \(cad, _) -> candidateDiss cad <= currentDiss
      filtered = filter predicate pool
  in if null filtered then pool else filtered

-------------------------------------------------------------------------------
-- Pedal Tone Filter
-------------------------------------------------------------------------------

-- |Filter the candidate pool by pedal tone constraints.
--
-- Required tones must be present in every candidate chord (as absolute pitch
-- classes, anywhere in the chord — root or upper voices).
-- Preferred tones (@?@ suffix in input) are applied when doing so leaves at
-- least @minPedalPool@ candidates; otherwise they are relaxed and only required
-- tones are enforced. A pedal no candidate can hold is given up for the
-- step: the filter never returns an empty pool.
applyPedalFilter :: ParsedContext -> H.CadenceState -> [(H.Cadence, a)] -> [(H.Cadence, a)]
applyPedalFilter pctx currentState pool
  | IntSet.null req && IntSet.null pref = pool
  | otherwise =
      let cadenceAbsPCs = IntSet.fromList . arrivalPitches (pcMovementFrame pctx) currentState
          combined     = IntSet.union req pref
          reqFiltered  = filter (IntSet.isSubsetOf req     . cadenceAbsPCs . fst) pool
          combFiltered = filter (IntSet.isSubsetOf combined . cadenceAbsPCs . fst) pool
          result
            | not (IntSet.null pref)
              && length combFiltered >= minPedalPool = combFiltered
            | not (null reqFiltered)                 = reqFiltered
            | otherwise                              = pool
      in result
  where
    req  = pcPedalRequired pctx
    pref = pcPedalPreferred pctx

-- |Minimum candidate pool size when applying preferred pedal tones.
-- If fewer candidates remain after applying required+preferred tones,
-- the preferred constraint is relaxed to required-only.
minPedalPool :: Int
minPedalPool = 10

-------------------------------------------------------------------------------
-- R Constraint Filtering
-------------------------------------------------------------------------------

-- |Core filter with optional bass target override from rise\/fall direction.
-- When bassTarget is Just, the bass note must equal the target exactly.
-- When Nothing, falls back to the standard set-membership check.
matchesContextWithTarget :: Maybe Int -> ParsedContext -> H.CadenceState -> H.Cadence -> Bool
matchesContextWithTarget bassTarget pctx currentState cadence =
  let -- The candidate's pitch classes as it would sound after this state
      absolutePitches = arrivalPitches (pcMovementFrame pctx) currentState cadence

      -- Bass note is the FIRST interval (fundamental), not minimum!
      bassInt = case absolutePitches of { [] -> 0; (p : _) -> p }

      -- All absolute chord pitches must be in effective overtones (IntSet lookup).
      -- When bass direction targets a specific note, exempt that pitch class
      -- from the overtone check — allows chromatic passing bass notes
      -- (e.g. D# in a G major context) while still constraining upper voices.
      -- 'pcStrictContainment' (set by 'Harmonic.Framework.Builder.genP') disables the bass exemption so
      -- the candidate's bass must also lie in the narrowed overtone set.
      pitchesToCheck
        | pcStrictContainment pctx = absolutePitches
        | otherwise = case bassTarget of
            Just target -> filter (/= target) absolutePitches
            Nothing     -> absolutePitches
      overtonesMatch = all (`IntSet.member` pcEffectiveOvertones pctx) pitchesToCheck

      -- Bass note check: exact target if rise\/fall active, otherwise set membership
      bassMatch = case bassTarget of
        Just target -> bassInt == target
        Nothing     -> pcIsRootsWild pctx
                       || bassInt `IntSet.member` pcAllowedBassNotes pctx

  in overtonesMatch && bassMatch

-------------------------------------------------------------------------------
-- State Advancement
-------------------------------------------------------------------------------

-- |A cadence's pitch classes as it would sound after a state, bass first.
-- Every filter and the advance itself place the next chord through
-- 'H.arrivalBass', so they cannot disagree about where a candidate lands.
arrivalPitches :: H.MovementFrame -> H.CadenceState -> H.Cadence -> [Int]
arrivalPitches frame current next =
  let bass = P.unPitchClass (H.arrivalBass frame current next)
  in [ (P.unPitchClass i + bass) `mod` 12 | i <- H.cadenceIntervals next ]

-- |Advance the CadenceState with full trace of intermediate values
-- Used for maximum verbosity diagnostics (gen'')
-- Enharmonic spelling is inferred from the new chord's absolute pitch content
-- using the 3-layer inferSpelling system (3-set match → 2-set match → root fallback).
advanceStateTraced :: H.MovementFrame -> Maybe H.EnharmonicSpelling -> H.CadenceState -> H.Cadence -> (H.CadenceState, AdvanceTrace)
advanceStateTraced frame keyBias currentState newCadence =
  let currentRootPC = P.pitchClass (H.stateCadenceRoot currentState)
      movement = H.cadenceMovement newCadence
      movementInterval = H.fromMovement movement
      -- The state's root field is the chord's BASS: an inverted arrival
      -- sits its inversion offset below the root the movement lands on.
      newRootPC = H.arrivalBass frame currentState newCadence
      -- Infer spelling from the new chord's absolute pitches
      tones = map P.unPitchClass $ H.cadenceIntervals newCadence
      absolutePitches = map (\t -> (t + P.unPitchClass newRootPC) `mod` 12) tones
      inferredSpelling = H.inferSpelling absolutePitches
      -- Spelling precedence:
      --   1. A declared key signature fixes the enharmonic side for the
      --      whole walk — a flat-side key never spells sharp.
      --   2. While the root pitch class stands still, the spelling stands
      --      still: per-bar re-inference alone can flip side when an upper
      --      tone changes over a stationary root.
      --   3. Enharmonically ambiguous patterns adopt the prior spelling.
      --   4. Otherwise, infer from absolute pitch content.
      newSpelling = case keyBias of
        Just ks -> ks
        Nothing
          | newRootPC == currentRootPC       -> H.stateSpelling currentState
          | H.isAmbiguousPattern absolutePitches -> H.stateSpelling currentState
          | otherwise                        -> inferredSpelling
      newRoot = H.enharmonicFunc newSpelling newRootPC
      newState = H.CadenceState newCadence newRoot newSpelling

      -- Build trace
      enharmName = case newSpelling of
        H.FlatSpelling -> "flat"
        H.SharpSpelling -> "sharp"
      leftRoot = H.frameRoot frame currentState
      trace = AdvanceTrace
        { atCurrentRoot = show (H.enharmonicFunc (H.stateSpelling currentState) leftRoot)
        , atCurrentRootPC = P.unPitchClass leftRoot
        , atMovement = show movement
        , atMovementInterval = P.unPitchClass movementInterval
        , atNewRootPC = P.unPitchClass (H.frameRoot frame newState)
        , atNewBassPC = P.unPitchClass newRootPC
        , atEnharmFunc = enharmName
        , atNewRoot = show (H.enharmonicFunc newSpelling (H.frameRoot frame newState))
        , atNewBass = show newRoot
        }
  in (newState, trace)

-------------------------------------------------------------------------------
-- Context-aware starting cue
-------------------------------------------------------------------------------

-- |True when a state names as a root-position structure — its bass IS
-- its named root. Triad-sized states re-name through the display seam's
-- own chord builder ('H.fromCadenceState'), whose functionality carries
-- an @Inv@ tag for every recognised inversion shape (maj\/min\/dim first
-- and second inversions; the sus shapes @[0,2,7]@ and @[0,5,10]@ name as
-- @sus2@ and @7sus4no5@ and carry none) — the same tags that make
-- 'Harmonic.Rules.Types.Progression.showTriad' render a slash chord. A
-- bare @\'\/\'@ test would misfire: @sus2\/4@ names carry the character
-- without being slash chords. Extended states pass — no triad-inversion
-- vocabulary applies; the jazz cue filters its slash structures by node
-- key instead. Every random-cue pool filters on this: an uncued bar 1
-- never opens on a slash chord, and inversions enter a progression only
-- by the walk's choice or the caller's explicit cue.
rootPositionCue :: H.CadenceState -> Bool
rootPositionCue cs
  | length (H.cadenceIntervals (H.stateCadence cs)) > 3 = True
  | otherwise = case H.fromCadenceState cs of
      H.Chord _ fn _ -> not ("Inv" `isInfixOf` fn)

-- |Draw a random starting chord INSIDE the caller's tonal context: the
-- root from the resolved roots filter, the tones from the key-filtered
-- overtone set (via 'possibleTriads', the same pool builder the strata
-- cue uses), required pedal tones honoured where the pool allows —
-- and filtered to root-position structures via 'rootPositionCue'. A
-- fully wildcard context defers to the caller's '_gcCue' — plain
-- @seek "*" $ gen@ is unchanged. The gen \/ genE \/ grid counterpart of
-- 'Harmonic.Framework.Builder.StrataGen.strataStartCue': without it an
-- uncued walk under @hcKey "3b"@ opens out of key three draws in four
-- (only three major triads fit a seven-tone key set) and snaps into key
-- from bar 2 — the R constraints filter transitions, never bar 1.
--
-- The root keeps the walk's own bass exemption (@pcStrictContainment@
-- 'False'): a root named outside the key still cues, voiced over key
-- tones. An unsatisfiable context (empty pool even after the pedal
-- filter relaxes) falls back to the legacy draw rather than erroring —
-- bar 1 is the human aberration channel, never a wall.
tonalStartCue :: GenConfig -> IO H.CadenceState
tonalStartCue gc
  | pcIsKeyWild pctx && pcIsOvertonesWild pctx && pcIsRootsWild pctx
      && IntSet.null (pcPedalRequired pctx) = _gcCue gc
  | otherwise = do
      rng <- createSystemRandom
      let allowed = IntSet.toList (pcEffectiveOvertones pctx)
          roots | pcIsRootsWild pctx = allowed
                | otherwise          = IntSet.toList (pcAllowedBassNotes pctx)
          probe (r, ivs) =
            let nm = H.enharmonicFunc H.FlatSpelling (P.mkPitchClass r)
            in H.initCadenceState 0 (show nm) ivs
          pool0 = [ cand
                  | r <- roots
                  , pcs <- possibleTriads (r, nub (sort (r : allowed)))
                  , let cand = (r, [ (p - r) `mod` 12 | p <- pcs ])
                  , rootPositionCue (probe cand) ]
          pedalOk (r, ivs) =
            all (\p -> (p - r) `mod` 12 `elem` ivs)
                (IntSet.toList (pcPedalRequired pctx))
          pool = case filter pedalOk pool0 of
                   [] -> pool0
                   ps -> ps
      case pool of
        [] -> _gcCue gc
        _  -> do
          i <- uniformR (0, length pool - 1) rng
          let (rootPC, ivs) = pool !! i
              spelling = maybe H.FlatSpelling id (pcKeySpelling pctx)
              rootName = H.enharmonicFunc spelling (P.mkPitchClass rootPC)
          pure (H.initCadenceState 0 (show rootName) ivs)
  where
    pctx = parseContextOnce (_gcTonal gc)


-- |How many of a walk's steps broke a non-optional rise\/fall spec: the
-- compliance measure 'Harmonic.Framework.Builder.attempt' ranks by before score. The walk is named
-- by the bar its first step wrote and the number of steps it took (bar 2
-- and one fewer than the bars for a whole generation; the range for a
-- regeneration, which may wrap), and only its own steps are judged.
--
-- A step is judged on the bass it leaves and the bass it arrives on, the
-- way the walk judges a candidate: it keeps the spec when it lands on its
-- own target (the nth allowed root above or below, which may lie more
-- than a tritone away), or when its bass moves the asked way along the
-- shorter path. The target is the step's own: a rotation (@rise\<1 6\>@)
-- gives each step one choice, as 'resolveBassDirection' deals them, and
-- a step is not excused by landing on another step's. A random pick
-- (@rise\<1,6\>@) may have drawn any of its choices. A stored movement
-- cannot serve: in the root frame an inverted arrival's movement is its
-- root's, not its bass's. A repeated bass and a tritone keep neither
-- kind. No spec, or an optional (@?@) spec whose steps may legitimately
-- skip, counts nothing. The walk's relaxation ladder still runs per
-- step; this only lets @attempt N K@ prefer the walks where relaxation
-- never had to surrender the direction — K buys rule character, not just
-- score.
directionViolations :: ParsedContext -> Int -> Int -> Prog.Progression -> Int
directionViolations pctx firstBar steps prog =
  case pcBassDirectionSpec pctx of
    Just spec | not (bdsOptional spec), n > 1 ->
      let nth = case bdsKind spec of { RiseK -> nthAbove; FallK -> nthBelow }
          cs  = bdsChoices spec
          choicesAt j = case bdsSelector spec of
            BDRotate | not (null cs) -> [cs !! (j `mod` length cs)]
            _                        -> cs
          onTarget j a b = any (\c -> nth c a (pcAllowedBassNotes pctx) == b) (choicesAt j)
          asAsked a b = case (bdsKind spec, H.toMovement (P.mkPitchClass a) (P.mkPitchClass b)) of
            (FallK, H.Desc _) -> True
            (RiseK, H.Asc _)  -> True
            _                 -> False
          ok j = let i = (firstBar - 1 + j) `mod` n
                     a = basses !! ((i - 1) `mod` n)
                     b = basses !! i
                 in onTarget j a b || asAsked a b
      in length (filter (not . ok) [0 .. steps - 1])
    _ -> 0
  where
    basses = map (P.unPitchClass . P.pitchClass . H.stateCadenceRoot) (toList (Prog.unProgression prog))
    n = length basses
