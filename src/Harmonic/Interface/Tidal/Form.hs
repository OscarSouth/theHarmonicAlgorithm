-- |
-- Module      : Harmonic.Interface.Tidal.Form
-- Description : Kinetics framework for form-driven range gating
--
-- Encodes macro-level compositional arc as programmable structure, realised
-- as TidalCycles patterns, looping endlessly.
--
-- A form is a list of nodes. Each node fixes a point in time and the two
-- signals that drive everything downstream: /kinetics/ (how active the music
-- is) and /dynamics/ (how loud). Instruments gate themselves on kinetics, so
-- the arc is written once and every line follows it.
--
-- Nodes come in two time bases — 'at' takes wall-clock seconds, 'rh' takes
-- bars (rehearsal marks). Primed variants ('at'', 'rh'') snap rather than
-- interpolate, for a hard cut into a new section:
--
-- @
-- form =           -- time    k     d
--   [ rh    1      0.0   0.0   s
--   , rh   17      0.2   0.3   s    -- elements layer in
--   , rh'  29      0.35  0.55  s    -- riser: sparse but loud, then snap
--   , rh   33      1.0   1.0   s    -- drop
--   ]
-- @
--
-- The form is compiled into an 'IK' — the performance context every
-- instrument reads — by pairing it with a tempo and a chord-selection
-- pattern:
--
-- @k = iK tempo form (warp \"[1 2 3 4]\/4\")@
--
-- The simplest useful form is a single constant node, which holds one
-- progression at full kinetics forever:
--
-- @form = [ at 0 1.0 1.0 s ]@

module Harmonic.Interface.Tidal.Form
  ( -- * Types
    FormNode(..)
  , FormTime(..)
  , Transition(..)
  , Kinetics(..)
  , IK

    -- * Construction
  , at
  , at'
  , rh
  , rh'
  , iK
  , lK

    -- * Realization
  , formK

    -- * Primitives
  , beatsPerBar
  , inBand
  , ki
  , slate
  , mark
  , mark'
  , markbar
  , marksec
  , markAt
  , kinPick
  , isolate
  , isolate'
  , withForm

    -- * Piece clock
  , inBlock
  , pieceClock
  , blockOffset
  , pieceControls

  ) where

import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Sound.Tidal.Context

-------------------------------------------------------------------------------
-- Types
-------------------------------------------------------------------------------

-- |A node's position in time — wall-clock 'Secs' elapsed (0 = the start) or
-- musical 'Bars' (4\/4), numbered from 1 as the 12 Step counts them (bar 1 =
-- the start). Resolved to Tidal cycles at realization (see 'formK'). Mix freely
-- in one form.
data FormTime = Secs Double | Bars Double
  deriving (Show, Eq)

-- |How a section moves to the next node: 'Smooth' (ramped) or 'Snap'
-- (hold this node's value, then jump on the next node's exact time).
data Transition = Smooth | Snap
  deriving (Show, Eq)

-- |A node in a form definition: a point in time with kinetics level,
-- dynamic level, active progression, and the transition style of the
-- section starting here.
data FormNode = FormNode
  { fnTime     :: FormTime                -- ^ Position (seconds or bars)
  , fnKinetics :: Double                  -- ^ 0.0-1.0 kinetics level
  , fnDynamic  :: Double                  -- ^ 0.0-1.0 dynamic level
  , fnProg     :: PC.ProgressionContext   -- ^ Active 3-layer progression at this node
  , fnTrans    :: Transition              -- ^ Transition of the segment starting at this node
  } deriving (Show, Eq)

-- |Realized form: continuous and discrete signals for live performance.
data Kinetics = Kinetics
  { kSignal   :: Pattern Double                -- ^ Kinetics level 0-1 (continuous interpolated)
  , kDynamic  :: Pattern Double                -- ^ Dynamic envelope 0-1 (continuous interpolated)
  , kProg     :: Pattern PC.ProgressionContext -- ^ Active 3-layer progression (step function)
  , kProgs    :: [PC.ProgressionContext]       -- ^ The distinct progressions 'kProg' can emit —
                                               --   finite and known at construction (form nodes,
                                               --   or the single 'lK' progression). Voicing
                                               --   caches derive from THIS list, exactly and
                                               --   horizon-free, instead of sampling 'kProg'
                                               --   over an arbitrary time window.
  , kLoopSecs :: Double                        -- ^ Form total duration in seconds; 0 = atemporal
                                               --   (single-node iK or lK). Consumers like the
                                               --   4-char-display helper read this to drive a
                                               --   wall-clock counter that wraps every kLoopSecs.
  , kCps      :: Double                        -- ^ Cycles per second at form construction
                                               --   (= bpm\/60). Used by the display broadcaster to
                                               --   convert cycle time → seconds. Stays coherent
                                               --   with Tidal's actual cps because both are
                                               --   derived from the same @bpm@ on every launcher
                                               --   re-evaluation.
  , kBpm      :: Double                        -- ^ The tempo the form was realised at. Seconds
                                               --   resolve to cycles through it exactly
                                               --   (@secsToCycles@); 'kCps' is its rounded quotient.
  , kLoopCycles :: Rational                    -- ^ Form length in cycles, exact; 0 = atemporal.
                                               --   The one loop length the form's own signals,
                                               --   'mark' cues and the displays all wrap on, so
                                               --   they turn over on the same instant.
  , kDegrees  :: Int -> Bool                   -- ^ Launcher-wide degree filter, applied by
                                               --   @arrange@ on top of each line's own range
                                               --   ('isolate', 'isolate''); @const True@ = all.
  , kRow      :: Pattern Int                   -- ^ The form row in play: its index in the
                                               --   list as written (0 = the first), each
                                               --   event's whole spanning the row's segment.
  , kBar      :: Pattern Time                  -- ^ The score time in play: the piece time
                                               --   itself, or the printed time under
                                               --   'Harmonic.Interface.Tidal.Score.assembleK'.
  , kOrder    :: Pattern [(Int, Int)]          -- ^ The words of the @assemble@ order in play,
                                               --   as (offset, length) in its string; silence
                                               --   outside 'Harmonic.Interface.Tidal.Score.assembleK'.
  }

-- |Performance context: Kinetics bundled with chord selection pattern.
-- Reduces parameter threading — @r@ and @k@ are always passed together.
type IK = (Kinetics, Pattern Int)

-------------------------------------------------------------------------------
-- Construction
-------------------------------------------------------------------------------

-- |Form node builders. Time unit and transition are orthogonal:
-- @at@\/@at'@ take wall-clock seconds elapsed, @rh@\/@rh'@ take musical bar
-- numbers (rehearsal marks, 4\/4, bar 1 = the start of the form);
-- unprimed = smooth transition, primed = snap.
--
-- @at  0 0 0 s@   seconds, smooth   @rh  10 0.5 0.5 s@   bars, smooth
-- @at' 60 1 1 s@  seconds, snap     @rh' 18 0.9 0.9 s@  bars, snap
at, at', rh, rh' :: Double -> Double -> Double -> PC.ProgressionContext -> FormNode
at  t k d pc = FormNode (Secs t) k d pc Smooth
at' t k d pc = FormNode (Secs t) k d pc Snap
rh  b k d pc = FormNode (Bars b) k d pc Smooth
rh' b k d pc = FormNode (Bars b) k d pc Snap

-- |Construct performance context from BPM, form nodes, and chord selection.
--
-- @k = iK tempo [at 0 0 0 s, at 30 1 1 s] (warp \"[1 2 3 4]\/8\")@
iK :: Double -> [FormNode] -> Pattern Int -> IK
iK bpm nodes chordPat = onPieceClock (formK bpm nodes, chordPat)

-- |Live kinetics: build IK from reactive kinetics\/dynamics signals.
-- Bypasses form interpolation — use when the envelope is driven by live
-- input (e.g. MIDI CC) rather than a static keyframed form.
--
-- @k = lK exP exP s r@  -- pedal drives both kinetics and dynamics
lK :: Pattern Double          -- ^ Kinetics signal (0-1, live)
   -> Pattern Double          -- ^ Dynamics signal (0-1, live)
   -> PC.ProgressionContext   -- ^ Active 3-layer progression
   -> Pattern Int             -- ^ Chord-selection pattern
   -> IK
lK sigP dyn pc chordPat = onPieceClock (kin, chordPat)
  where
    -- Atemporal: no loop, and no tempo of its own.
    kin = Kinetics
      { kSignal = sigP, kDynamic = dyn, kProg = pure pc, kProgs = [pc]
      , kLoopSecs = 0, kCps = 0, kBpm = 0, kLoopCycles = 0
      , kDegrees = const True, kRow = pure 0, kBar = sig id, kOrder = silence }

-- The time-varying parts of a context, on the piece clock (see 'pieceClock').
onPieceClock :: IK -> IK
onPieceClock (kin, chordPat) =
  ( kin { kSignal  = pieceClock (kSignal kin)
        , kDynamic = pieceClock (kDynamic kin)
        , kProg    = pieceClock (kProg kin)
        , kRow     = pieceClock (kRow kin)
        , kBar     = pieceClock (kBar kin) }
  , pieceClock chordPat )

-------------------------------------------------------------------------------
-- Realization
-------------------------------------------------------------------------------

-- |Beats per bar for 'Bars' resolution. 4\/4, matching BootTidal's @bar@ helper
-- (1 bar = 4 cycles, since @cps = bpm\/60@ makes a cycle one beat).
beatsPerBar :: Double
beatsPerBar = 4

-- |Bars are numbered musically: bar 1 starts at cycle 0, as the 12 Step counts.
barCycles :: Double -> Double
barCycles b
  | b < 1     = error ("bar " ++ show b ++ ": bars count from 1 (bar 1 = the start of the form)")
  | otherwise = (b - 1) * beatsPerBar

-- |Seconds from form start as cycles at a tempo, exactly. A boundary meant
-- for a beat has to fall ON it: in floating point, 60 seconds at 124 bpm
-- is 124.00000000000001 cycles, and the onset of the note on that beat
-- then belongs to the section before.
secsToCycles :: Double -> Double -> Rational
secsToCycles bpm secs = toRational secs * toRational bpm / 60

-- |A form time as exact cycles from form start, at a tempo.
timeCycles :: Double -> FormTime -> Rational
timeCycles bpm ft = case ft of
  Secs secs -> secsToCycles bpm secs
  Bars b    -> toRational (barCycles b)

-- |Resolve a node's position to Tidal cycles from form start.
nodeCycles :: Double -> FormNode -> Rational
nodeCycles bpm = timeCycles bpm . fnTime

-- |Node position in wall-clock seconds (for 'kLoopSecs' \/ the display).
nodeSecs :: Double -> FormNode -> Double
nodeSecs cpsV nd = case fnTime nd of
  Secs secs -> secs
  Bars b    -> barCycles b / cpsV

-- |Realize a form definition into Kinetics signals at a given BPM.
-- Single-node forms produce constant signals (global state).
-- Multi-node forms produce per-segment signals — smooth (ramp) or snap (step)
-- per each node's 'fnTrans' — and a step-function progression, looping at the
-- form's total duration. Time is resolved from each node's 'FormTime'.
--
-- Contract details:
--
-- * The LAST node is the loop terminator, not a playable section: segments
--   run between consecutive node pairs, and the final node's time sets
--   'kLoopSecs'. Its kinetics\/dynamic values only shape the ramp INTO it.
-- * A form whose first node is later than its start holds that node's
--   values from the start until the node.
-- * Nodes are sorted by resolved time before use, so a moved rehearsal
--   mark cannot produce negative-width segments. Nodes sharing a time
--   yield a zero-width segment (the earlier one is inaudible).
-- * @formK bpm []@ yields silence on every signal — safe to evaluate
--   mid-edit; nothing sounds until a node exists.
-- * Smooth ramps render at 16 steps per SEGMENT regardless of length
--   (see @formSignal@) — a long segment crosses kinetics thresholds on a
--   correspondingly coarse grid.
formK :: Double -> [FormNode] -> Kinetics
formK bpm nodes0 = Kinetics
  { kSignal   = formSignal cyc nodes fnKinetics
  , kDynamic  = formSignal cyc nodes fnDynamic
  , kProg     = formStep   cyc [ (nd, fnProg nd) | nd <- nodes ]
  , kProgs    = nub (map fnProg nodes)
  , kLoopSecs = case nodes of
                  (_:_:_) -> nodeSecs cpsV (last nodes)   -- multi-node: form duration (seconds)
                  _       -> 0                           -- single-node or empty: atemporal
  , kCps      = cpsV
  , kBpm      = bpm
  , kLoopCycles = case nodes of
                  (_:_:_) -> cyc (last nodes)
                  _       -> 0
  , kDegrees  = const True
  , kRow      = formStep cyc (sortOn (cyc . fst) (zip nodes0 [0 ..]))
  , kBar      = sig id
  , kOrder    = silence
  }
  where
    cpsV = bpm / 60
    cyc  = nodeCycles bpm
    -- Nodes sorted by resolved time: an out-of-order form (a rehearsal
    -- mark moved without reordering the list) would otherwise give
    -- negative-width timecat segments with no diagnostic.
    nodes = sortOn cyc nodes0

-- |Kinetics\/dynamic signal: piecewise per segment, ramped when the segment's
-- start node is 'Smooth', held (stepped) when 'Snap'. Single node: constant.
-- Ramp resolution is a fixed 16 steps per segment (a 148-second segment
-- moves in ~9-second stairs) — deliberate coarseness so instrument
-- activation bands switch on a musically legible grid rather than
-- per-event.
formSignal :: (FormNode -> Rational) -> [FormNode] -> (FormNode -> Double) -> Pattern Double
formSignal _   []     _        = silence
formSignal _   [node] accessor = pure (realToFrac $ accessor node)
formSignal cyc nodes@(n0 : _) accessor =
  let totalCycles = cyc (last nodes) :: Time
      pairs       = zip nodes (drop 1 nodes)
      segments    = [ (cyc n0, pure (realToFrac $ accessor n0)) | cyc n0 > 0 ] ++
                    [ ( cyc n2 - cyc n1
                      , case fnTrans n1 of
                          Snap   -> pure (realToFrac $ accessor n1)
                          Smooth -> segment 16 $ range (realToFrac $ accessor n1)
                                                       (realToFrac $ accessor n2) saw
                      )
                    | (n1, n2) <- pairs
                    ]
  in slow (pure totalCycles) $ timecat segments

-- |Step signal: hold each node's value until the next (progression can't ramp).
-- Independent of 'fnTrans'. Single node: constant value. The nodes come
-- sorted by time, each with its value.
formStep :: (FormNode -> Rational) -> [(FormNode, a)] -> Pattern a
formStep _   []       = silence
formStep _   [(_, v)] = pure v
formStep cyc nodes@((n0, v0) : _) =
  let totalCycles = cyc (fst (last nodes)) :: Time
      pairs       = zip nodes (drop 1 nodes)
      segments    = [ (cyc n0, pure v0) | cyc n0 > 0 ] ++
                    [ ( cyc n2 - cyc n1
                      , pure v1
                      )
                    | ((n1, v1), (n2, _)) <- pairs
                    ]
  in slow (pure totalCycles) $ timecat segments

-------------------------------------------------------------------------------
-- Primitives
-------------------------------------------------------------------------------

-- |Kinetics band membership, the one predicate behind every kinetics gate
-- ('ki', 'slate', the instrument lines' activation bands, the windows of
-- 'kinPick', 'Harmonic.Interface.Tidal.Devices.RC10R.rcGate'):
-- @lo <= x < hi@, and a band reaching 1 includes 1. Bands that meet hand over
-- at the shared value with no overlap: at exactly 0.35, @(0.35, 0.7)@ plays and
-- @(0, 0.35)@ does not, so a voice written in both never sounds twice.
inBand :: (Double, Double) -> Double -> Bool
inBand (lo, hi) x = x >= lo && (x < hi || (hi >= 1 && x <= hi))

-- |Range gate: mask a pattern by kinetics signal level.
-- Events pass only while kSignal is in the band (see 'inBand').
ki :: (Double, Double) -> IK -> Pattern a -> Pattern a
ki band (kin, _) = mask (fmap (inBand band) (kSignal kin))

-- |Gated stack: stack patterns and gate by kinetics range.
slate :: (Double, Double) -> IK -> [Pattern a] -> Pattern a
slate band k pats = ki band k $ stack pats

-- |Form-relative cue: place patterns ONCE per form loop at a form time. The
-- list is stacked (the shape of 'slate'); each pattern's first cycle is squeezed
-- into the one-beat window starting at that time, so a plain one-note pattern
-- fires exactly on the beat and @\"1 1\"@ gives two hits within it. Loops in
-- lockstep with 'kSignal' — the same @slow loopCycles@ wrap as @formSignal@ —
-- so a cue and the kinetics can never drift apart. NOT kinetics-gated: a
-- placement is absolute (the launcher's @|* vel d@ still applies).
--
-- Time-unit doctrine: unprimed = bars, primed = seconds. 'mark' takes musical
-- bar numbers as written for 'rh' nodes (bar 1 = cycle 0, the number the 12 Step
-- shows); 'mark'' takes seconds elapsed as for 'at' nodes (the 12 Step's seconds
-- counter reads the same) and, like them, assumes cps has been constant since
-- cycle 0. 'markbar' \/ 'marksec' are synonyms.
--
-- Atemporal forms (single node, 'lK') fire once at absolute cycles. A time at
-- or beyond the loop end, or no cps, is silence.
--
-- @, mark 34 k [ pad 1 |* vel 0.9 ]      -- speech sample on the drop@
markAt :: FormTime -> IK -> [Pattern a] -> Pattern a
markAt ft (kin, _) pats =
  let body  = stack pats
      cpsV  = kCps kin
      loopC = kLoopCycles kin :: Time
      c     = timeCycles (kBpm kin) ft :: Time
  in if cpsV <= 0 then silence
     else if loopC <= 0 then playFor c (c + 1) (rotR c body)
     else if c + 1 > loopC then silence
     else slow (pure loopC) $ compressArc (Arc (c / loopC) ((c + 1) / loopC)) body

-- |'markAt' in bars (see the doctrine there).
mark, markbar :: Double -> IK -> [Pattern a] -> Pattern a
mark    = markAt . Bars
markbar = mark

-- |'markAt' in seconds.
mark', marksec :: Double -> IK -> [Pattern a] -> Pattern a
mark'   = markAt . Secs
marksec = mark'

-- |Kinetics-windowed dispatch: partition [0,1] into N equal windows of
-- width 1\/N, where N = length pats, and play only the pattern whose
-- window contains the current kSignal. Windows are derived at call time;
-- any N >= 1 works (N=1 collapses to "always play this pattern").
--
-- Each window is a band under 'inBand': window i covers @[i\/N, (i+1)\/N)@
-- and the last also includes 1. At a shared edge the upper window plays and
-- the lower does not, so exactly one pattern plays at every value in [0,1]:
--
--   N=2 → [0, 1\/2), [1\/2, 1]
--   N=3 → [0, 1\/3), [1\/3, 2\/3), [2\/3, 1]
--
-- Empty list → silence. Outside [0,1] → silence (no window matches).
kinPick :: IK -> [Pattern a] -> Pattern a
kinPick _ [] = silence
kinPick (kin, _) pats =
  let nPats = fromIntegral (length pats) :: Double
      edge i = fromIntegral i / nPats
      window i p = mask (fmap (inBand (edge i, edge (i + 1))) (kSignal kin)) p
  in stack (zipWith window [0 :: Int ..] pats)

-- |A degree range for every line the launcher starts, applied in @k@:
--
-- @k = isolate (-4,2) $ iK tempo form (rep s 4)@
--
-- 'isolate' keeps degree indices lo..hi (inclusive), as a line's own
-- @(-9,9)@ does; 'isolate'' keeps only those outside it (lo and hi dropped).
-- Each line's own range still applies, so the two intersect, and calls
-- compose: @isolate (-9,4) . isolate' (0,0)@ is -9..4 without degree 0.
-- Lines that don't voice degree indices (drums, walking bass, subKick,
-- harmonics, kmap) are unaffected.
isolate, isolate' :: (Int, Int) -> IK -> IK
isolate  (lo, hi) = withDegrees (\d -> d >= lo && d <= hi)
isolate' (lo, hi) = withDegrees (\d -> d < lo || d > hi)

withDegrees :: (Int -> Bool) -> IK -> IK
withDegrees keep (kin, chordPat) =
  (kin { kDegrees = \d -> kDegrees kin d && keep d }, chordPat)

-- |Bridge helper: apply a function taking 'Harmonic.Rules.Types.ProgressionContext.ProgressionContext' to a Kinetics context.
-- Uses innerJoin to reactively switch when the form changes progressions.
withForm :: IK -> (PC.ProgressionContext -> Pattern ValueMap) -> Pattern ValueMap
withForm (kin, _) f = innerJoin $ fmap f (kProg kin)

-------------------------------------------------------------------------------
-- Piece clock
--
-- A score block ('Harmonic.Interface.Tidal.Score.bars') plays its written
-- patterns on a clock that starts at the block, so a figure starts on its
-- first note wherever the block sits. What a line reads from its 'IK' (the
-- chord selection, kinetics, dynamics and the form's progression) belongs to
-- the piece, not the block. The block records where its clock starts in the
-- query state; the IK's patterns read that record and answer at piece time.
-- Outside a block there is no record and both wrappers are identities.
-------------------------------------------------------------------------------

blockKey :: String
blockKey = "_blockStart"

-- |Where the enclosing block's clock starts, in piece cycles; 0 outside one.
-- Code that turns an event time into a piece position without going through
-- a pattern query (a chord lookup by 'queryArc') adds this to the time.
blockOffset :: State -> Time
blockOffset st = case Map.lookup blockKey (controls st) of
  Just (VR o) -> o
  _           -> 0

-- |A query's controller state as the piece sees it, without the block's
-- offset: what a lookup made at a piece time ('blockOffset' already added)
-- is given, so a selection on the piece clock is not moved twice.
pieceControls :: State -> ValueMap
pieceControls = Map.delete blockKey . controls

-- |A pattern whose clock starts at piece cycle @o@: its queries carry @o@,
-- added to any enclosing block's, for the IK patterns inside to read.
inBlock :: Time -> Pattern a -> Pattern a
inBlock o p = p { query = \st -> query p st { controls = Map.insert blockKey (VR (o + blockOffset st)) (controls st) } }

-- |A pattern on the piece clock: inside a block it is queried at piece time
-- and its events returned on the block's clock. 'iK' and 'lK' put every
-- time-varying part of a context on it.
pieceClock :: Pattern a -> Pattern a
pieceClock p = p { query = \st -> case blockOffset st of
  0 -> query p st
  o -> query (rotL o p) st { controls = Map.delete blockKey (controls st) } }
