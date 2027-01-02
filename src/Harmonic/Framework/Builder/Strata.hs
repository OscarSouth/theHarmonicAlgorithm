-- |
-- Module      : Harmonic.Framework.Builder.Strata
-- Description : Strata-first traversal helpers for the 'Harmonic.Framework.Builder.genP' paradigm
--
-- Helpers that decide which (strata, tristrata) pair bar @i@ is drawn from,
-- given the allowed tristrata list, the previous bar's assignment, and
-- optional per-bar constraints ('Harmonic.Framework.Builder.relStrata' \/ 'Harmonic.Framework.Builder.absStrata'). Pure functions;
-- no IO: the one draw takes its sample from the caller.

module Harmonic.Framework.Builder.Strata
  ( adjacentInTristrata
  , allowedNext
  , initialPlacement
  , modeForTriad
  , strataLayers
  , pickPartner
  , positionalPartner
  , positionOf
  , Leans(..)
  , stepWeight
  , selectNextSeeded
  ) where

import Data.List (nub, sort, sortBy)
import Data.Ord (comparing)
import Data.Maybe (listToMaybe)

import qualified Harmonic.Rules.Types.Harmony as H
import Harmonic.Rules.Types.Pitch (PitchClass, pitchClass, unPitchClass)
import Harmonic.Rules.Types.Scale
  ( StrataLabel, Tristrata(..), ModeResult(..)
  , tristrataStrataAt, tristrataOf, tristrataDissonance
  , strataChroma, classifyModeAt, modeChroma
  )

-- |Position of a strata inside a tristrata (1, 2, or 3); 'Nothing' if the
-- strata is not a member of that tristrata.
positionOf :: Tristrata -> StrataLabel -> Maybe Int
positionOf t s
  | ts1 t == s = Just 1
  | ts2 t == s = Just 2
  | ts3 t == s = Just 3
  | otherwise  = Nothing

-- |In-tristrata circular neighbourhood of a strata: positions @{p-1, p, p+1}@
-- mod 3 in the tristrata @t@, which in a three-strata tristrata is every
-- member. The current strata is included so a bar may repeat the previous
-- strata. Empty when the strata is not a member of @t@.
adjacentInTristrata :: Tristrata -> StrataLabel -> [StrataLabel]
adjacentInTristrata t s = case positionOf t s of
  Nothing -> []
  Just p  ->
    let positions = [ ((p - 2) `mod` 3) + 1
                    , p
                    , (p `mod` 3) + 1
                    ]
    in map (tristrataStrataAt t) positions

-- |Complete viable @(strata', tristrata')@ candidate set for a given
-- @(strata, tristrata)@ step, respecting the allowed-tristrata allow-list.
--
-- For every @(t', p')@ in @'tristrataOf' s@ where @t'@ is allowed, emit every
-- @(s', t')@ with @s'@ drawn from @'adjacentInTristrata' t' s@. The current
-- tristrata plays no part: the pool is every member of every allowed
-- tristrata that holds @s@, and keeping the tristrata is a lean in the
-- draw ('leanTri'), not a rule.
allowedNext :: [Tristrata] -> (StrataLabel, Tristrata) -> [(StrataLabel, Tristrata)]
allowedNext allowed (s, _t) =
  [ (s', t')
  | (t', _p') <- tristrataOf s
  , t' `elem` allowed
  , s' <- adjacentInTristrata t' s
  ]

-- |Initial @(strata, tristrata)@ placement: the supplied starting strata in
-- the lowest-dissonance allowed tristrata that contains it. 'Nothing' when
-- no allowed tristrata contains the strata: a strata paired with a tristrata
-- it is not a member of has no neighbours to walk to and no partner that
-- makes a mode.
initialPlacement :: [Tristrata] -> StrataLabel -> Maybe (StrataLabel, Tristrata)
initialPlacement allowed s =
  listToMaybe [ (s, t) | t <- sortBy (comparing tristrataDissonance)
                                     [ t' | (t', _) <- tristrataOf s, t' `elem` allowed ] ]

-- |Bar-0 \/ no-prior starter rule: pick a fixed partner strata inside the
-- given tristrata based on the current strata's position.
--
--   * pos 1 → ts2
--   * pos 2 → ts1
--   * pos 3 → ts1
--
-- Yields a 7-PC pair-union (which is what the framework guarantees inside a
-- single tristrata).
positionalPartner :: Tristrata -> StrataLabel -> StrataLabel
positionalPartner t s = case positionOf t s of
  Just 1 -> ts2 t
  Just 2 -> ts1 t
  Just 3 -> ts1 t
  _      -> ts2 t

-- |Choose a partner strata for the union construction at bar @i@.
--
-- Preference order:
--
--   1. The /most recent/ prior bar whose strata @≠ s_curr@ — "last
--      different" (preserves the user's intended behaviour for
--      mid-run bars where the mode reflects the incoming transition).
--   2. If no different prior bar exists (bar 0, or the entire history
--      so far shares @s_curr@), look /forward/ for the first future
--      bar whose strata @≠ s_curr@ — the "first @next@ different" rule.
--      This lets bar 0's mode reflect the /outgoing/ transition to the
--      next distinct strata, which is musically more informative than
--      the positional fallback.
--   3. Otherwise (single-strata run), fall back to 'positionalPartner'
--      inside the current bar's tristrata.
pickPartner :: [(StrataLabel, Tristrata)]   -- ^ full bar sequence (0-indexed)
            -> Int                          -- ^ current bar index
            -> StrataLabel                  -- ^ current strata
            -> Tristrata                    -- ^ current tristrata (used for fallback)
            -> StrataLabel
pickPartner barSeq i sCurr tCurr =
  case lastDifferent of
    Just sLast -> sLast
    Nothing    -> case firstForwardDifferent of
      Just sNext -> sNext
      Nothing    -> positionalPartner tCurr sCurr
  where
    lastDifferent =
      listToMaybe
        [ s
        | j <- [i - 1, i - 2 .. 0]
        , j >= 0
        , let (s, _) = barSeq !! j
        , s /= sCurr
        ]
    firstForwardDifferent =
      listToMaybe
        [ s
        | j <- [i + 1 .. length barSeq - 1]
        , let (s, _) = barSeq !! j
        , s /= sCurr
        ]

-- |Triad-anchored, history-aware mode selector for bar @i@.
--
-- Walks @barSeq@ backward from @i-1@ to find the most recent strata
-- @≠ barSeq[i].strata@; if none, uses 'positionalPartner' on
-- @barSeq[i].tristrata@. Unions @strataChroma sCurr@ with the partner's
-- chroma, then classifies via 'classifyModeAt' pinned to @triadRootPC@.
--
-- Returns 'ModeOk' for a normal classification; 'ModeInvalid' otherwise —
-- either the union doesn't have exactly 7 unique pitch classes, or the
-- 7-PC union doesn't classify under any of the 28 mode patterns pinned to
-- @triadRootPC@. Neither case is reachable from walk-legal input: every
-- 7-PC union of two strata is a transposition of the major, harmonic minor
-- or harmonic major scale (never the melodic minor) and classifies at all 7
-- of its tones (locked exhaustively by ScaleSpec), and walk triads are
-- contained in their strata, so
-- @triadRootPC@ is always in the union. No generation reaches
-- 'ModeInvalid': 'Harmonic.Framework.Builder.absStrata' and @relStrata@
-- only narrow the 'allowedNext' pool, and a tristrata lock that leaves the
-- starting strata out refuses to start. It answers a bar sequence built
-- by hand whose pair makes other than seven notes (two strata of one
-- tristrata always make seven), and stores the offending PCs faithfully.
modeForTriad :: [(StrataLabel, Tristrata)]
             -> Int
             -> Int                          -- ^ triad's harmonic root PC (0..11)
             -> ModeResult
modeForTriad barSeq i triadRootPC
  | i < 0 || i >= length barSeq = ModeInvalid []
  | otherwise =
      let (sCurr, tCurr) = barSeq !! i
          partnerStrata  = pickPartner barSeq i sCurr tCurr
          unionPCs       = nub (strataChroma sCurr ++ strataChroma partnerStrata)
      in if length unionPCs /= 7
           then ModeInvalid unionPCs
           else case classifyModeAt triadRootPC unionPCs of
                  Just m  -> ModeOk m
                  Nothing -> ModeInvalid unionPCs

-- |The strata and mode layers of a walk over its triads, bar for bar: the
-- bar's strata, and its mode ('modeForTriad'), each as the tones above the
-- triad's harmonic root, so they move with the progression and voice as
-- sets of five and of seven. A walk holds exactly these layers, whether
-- made in one pass or regenerated in part, so its saved chart writes
-- neither.
strataLayers :: [(StrataLabel, Tristrata)] -> [H.CadenceState] -> ([H.CadenceState], [H.CadenceState])
strataLayers barSeq chain = unzip (zipWith3 layers [0 ..] chain (map fst barSeq))
  where
    layers i cs s =
      let -- on an inversion the stored root is the bass; the layers stand
          -- on the chord's root
          rootNote = H.chordNoteName (H.fromCadenceState cs)
          rootPC   = unPitchClass (pitchClass rootNote)
          over :: [PitchClass] -> [Int]
          over chroma = sort (nub [ (unPitchClass p - rootPC) `mod` 12 | p <- chroma ])
          mode = case modeForTriad barSeq i rootPC of
                   ModeOk m         -> modeChroma m
                   ModeInvalid pcs  -> pcs
      in ( H.mkCadenceStatePCs rootNote H.Unison (over (strataChroma s))
         , H.mkCadenceStatePCs rootNote H.Unison (over mode) )

-- |How the walk leans from one bar to the next, as multipliers on what a
-- candidate costs: below 1 the walk leans toward it, 1 is no lean, above
-- 1 it leans away. A candidate's share of the draw is the inverse of its
-- cost.
data Leans = Leans
  { leanSame :: !Double  -- ^ on a candidate that stays on the strata of the bar before
  , leanFlip :: !Double  -- ^ on a candidate that returns to the strata of two bars before
  , leanTri  :: !Double  -- ^ on a candidate that keeps the tristrata of the bar before
  } deriving (Eq, Show)

-- |A candidate's weight in the draw, after the strata of two bars before
-- (where there is one) and the bar before. Every candidate has a weight:
-- a lean is never a rule, so a multiplier is held between a hundredth and
-- a hundred, and one that is not a number is no lean.
stepWeight :: Leans -> Maybe StrataLabel -> (StrataLabel, Tristrata) -> (StrataLabel, Tristrata) -> Double
stepWeight leans grand (sPrev, tPrev) (s, t) =
  1 / (cost (s == sPrev) (leanSame leans)
       * cost (Just s == grand && s /= sPrev) (leanFlip leans)
       * cost (t == tPrev) (leanTri leans))
  where
    cost holds x = if holds then held x else 1
    held x | isNaN x   = 1
           | otherwise = max 0.01 (min 100 x)

-- |Draw the next @(strata, tristrata)@ from a candidate pool by an @Int@
-- sample the caller drew from its generator. Each candidate is drawn in
-- proportion to its 'stepWeight', so with every lean at 1 the pool is
-- drawn from evenly. The pool is what 'allowedNext' permits (narrowed by
-- any pattern in force): the bar may stay on its strata, move to a
-- neighbour in the same tristrata, or pass through the strata into
-- another tristrata that holds it.
--
-- Returns 'Nothing' on an empty pool.
selectNextSeeded :: Leans
                 -> Int                               -- ^ rng sample (any Int)
                 -> Maybe StrataLabel                 -- ^ strata of two bars before
                 -> (StrataLabel, Tristrata)          -- ^ prior bar
                 -> [(StrataLabel, Tristrata)]        -- ^ candidate pool
                 -> Maybe (StrataLabel, Tristrata)
selectNextSeeded _     _    _     _    []   = Nothing
selectNextSeeded leans seed grand prev pool = Just (pick 0 (zip pool weights))
  where
    weights = map (stepWeight leans grand prev) pool
    -- the sample as a point along the weights laid end to end
    grain   = 1000003 :: Int
    point   = fromIntegral (seed `mod` grain) / fromIntegral grain * sum weights
    pick acc ((c, w) : rest)
      | point < acc + w || null rest = c
      | otherwise                    = pick (acc + w) rest
    pick _ [] = prev
