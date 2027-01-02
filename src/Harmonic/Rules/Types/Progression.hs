-- |
-- Module      : Harmonic.Rules.Types.Progression
-- Description : Progression type with Monoid structure and manipulation functions
-- 
-- This module defines 'Progression' as a sequence of 'CadenceState' values
-- with Monoid structure for composability.
--
-- DESIGN DECISION (from evaluation):
--   "Stick to the Strict interpretation for the data structure (Seq CadenceState).
--    Let the VoiceLeading module handle the cost calculation separately.
--    Don't over-complicate the data type itself."
--
-- Therefore:
--   * 'mempty' = empty progression
--   * '(<>)' = simple concatenation (seam smoothing is handled externally)
--
-- The manipulation functions (rotate, excerpt, insert, etc.) are ported
-- from legacy Arranger.hs to enable macro-level musical operations.

module Harmonic.Rules.Types.Progression
  ( -- * Core Type
    Progression(..)
  , VoiceFunction
  
    -- * Construction
  , singleton
  , fromCadenceStates
  
    -- * Queries
  , progLength
  , progChords
  , getCadenceState
  
    -- * Manipulation (ported from legacy Arranger.hs)
  , rotateProgression
  , rotateSeq
  , excerptProgression
  , excerptSeq
  , fuseProgression
  , interleaveSeq
  , transposeProgression
  , expandProgression
  
    -- * Splice Operations
  , spliceProgression
  , regenRange
  , fixMovementAt

    -- * Display Helpers
  , showTriad
  , showHarmony
  ) where

import GHC.Generics (Generic)
import Data.List (zip5)
import Data.Sequence (Seq, (><))
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import Data.List.Split (chunksOf)
import qualified Data.List as List
import qualified Data.Char as Char

import Harmonic.Rules.Types.Pitch (PitchClass(..), mkPitchClass, unPitchClass, NoteName(..), pitchClass)
import Harmonic.Rules.Types.Harmony (Chord(..), Cadence(..), CadenceState(..), fromCadenceState, MovementFrame, movementBetween, enharmonicFunc, inferSpelling, toFunctionalityChord)
import qualified Harmonic.Rules.Import.Jazz as J
import qualified Data.Text as T
import qualified Harmonic.Rules.Types.Scale as Sc

-------------------------------------------------------------------------------
-- Progression Type
-------------------------------------------------------------------------------

-- |A Progression is a sequence of CadenceStates.
-- Using 'Seq' for O(1) access to both ends and O(log n) concatenation.
--
-- Note: This is the "strict interpretation" - the sequence holds concrete
-- states, and voice leading costs are computed externally when needed.
newtype Progression = Progression { unProgression :: Seq CadenceState }
  deriving (Eq, Generic)

-- |Voice function type: extracts integer pitch sequences from progression
type VoiceFunction = Progression -> [[Int]]

-- |Visual Show instance for Progression (ported from legacy MusicData.hs).
-- Displays progressions in a 4-column grid with bar number labels.
-- Each chord is rendered using the enharmonic spelling stored in its CadenceState root.
-- The final grid shows consistent note names throughout the progression.
-- A bar that repeats the bar before it exactly (the same tones on the same
-- bass under the same name) is written @%@, as a chart writes it; the first
-- bar of a row is always named, so a row can be read without the one above.
instance Show Progression where
  show (Progression sq) 
    | Seq.null sq = "[empty progression]"
    | otherwise = 
      let cadenceStates = toList sq
          -- Get enharmonic function from each cadence's stored spelling
          enharms = map (enharmonicFunc . stateSpelling) cadenceStates
          -- Name each state via the cardinality dispatch (triads keep the
          -- historical showTriad path; 4+ note states are never reduced)
          showChords = zipWith showHarmony enharms cadenceStates
          sounding cs = (pitchClass (stateCadenceRoot cs), cadenceIntervals (stateCadence cs))
          cells = [ if col /= 0 && name == before && sounding cs == sounding prev
                         && not (null (cadenceIntervals (stateCadence cs)))
                      then "%" else name
                  | (i, name, before, cs, prev) <- zip5 [0 :: Int ..] showChords ("" : showChords)
                                                        cadenceStates (take 1 cadenceStates ++ cadenceStates)
                  , let col = i `mod` 4 ]
          -- Pad each chord string to fixed width (14 chars) and add separator
          paddedChords = map ((++"|   ") . padTo 14) cells
          -- Group into lines of 4 chords with bar labels (consistent 3-space indent)
          barLabels = "\n   1   ||   "
                    : [ "\n   " ++ padTo 5 (show bar) ++ "|   " | bar <- [5, 9 ..] :: [Int] ]
          groupedChords = chunksOf 4 paddedChords
          -- Format each 4-bar group (remove trailing separator)
          formattedGroups = map (init . init . init . concat) groupedChords
          -- Combine with labels
          result = concat $ zipWith (++) barLabels formattedGroups
      in result ++ "|\n"
    where
      padTo n s = s ++ replicate (n - length s) ' '

-- |Monoid instance: empty progression as identity, concatenation as operation.
-- The "seam" between concatenated progressions is NOT automatically smoothed;
-- that responsibility lies with the VoiceLeading module.
instance Semigroup Progression where
  (<>) :: Progression -> Progression -> Progression
  (Progression a) <> (Progression b) = Progression (a >< b)

instance Monoid Progression where
  mempty :: Progression
  mempty = Progression Seq.empty

-------------------------------------------------------------------------------
-- Construction
-------------------------------------------------------------------------------

-- |Create a progression from a single CadenceState
singleton :: CadenceState -> Progression
singleton cs = Progression (Seq.singleton cs)

-- |Create a progression from a list of CadenceStates
fromCadenceStates :: [CadenceState] -> Progression
fromCadenceStates = Progression . Seq.fromList

-------------------------------------------------------------------------------
-- Queries
-------------------------------------------------------------------------------

-- |Get the length of a progression
progLength :: Progression -> Int
progLength = Seq.length . unProgression

-- |Extract all chords from a progression
progChords :: Progression -> [Chord]
progChords (Progression sq) = map fromCadenceState (toList sq)

-- |Get a CadenceState at a specific index (1-indexed for user friendliness)
getCadenceState :: Progression -> Int -> Maybe CadenceState
getCadenceState (Progression sq) idx = Seq.lookup (idx - 1) sq

-------------------------------------------------------------------------------
-- Manipulation Functions (Ported from legacy Arranger.hs)
-------------------------------------------------------------------------------

-- |Rotate a progression by n positions
-- Positive n rotates left (first elements move to end)
-- Negative n rotates right (last elements move to front)
rotateProgression :: Int -> Progression -> Progression
rotateProgression n (Progression sq) = Progression (rotateSeq n sq)

-- |Element-agnostic core of 'rotateProgression', shared with the
-- provenance sequence so layers and provenance permute in lockstep.
rotateSeq :: Int -> Seq.Seq a -> Seq.Seq a
rotateSeq n sq
  | Seq.null sq = sq
  | otherwise =
    let len = Seq.length sq
        n' = n `mod` len
        (front, back) = Seq.splitAt n' sq
    in back >< front

-- |Extract a subsequence from a progression. Start and end are 1-indexed,
-- inclusive and held to the progression's own bars; a start past the end
-- wraps (bars start..N, then 1..end), the range rule regeneration uses.
excerptProgression :: Int -> Int -> Progression -> Progression
excerptProgression start end (Progression sq) =
  Progression (excerptSeq start end sq)

-- |Element-agnostic core of 'excerptProgression', shared with the
-- provenance sequence.
excerptSeq :: Int -> Int -> Seq.Seq a -> Seq.Seq a
excerptSeq start end sq
  | start' <= end' = Seq.take (end' - start' + 1) (Seq.drop (start' - 1) sq)
  | start  >  end  = Seq.drop (start' - 1) sq >< Seq.take end' sq
  | otherwise      = Seq.empty
  where
    n      = Seq.length sq
    start' = max 1 start
    end'   = max 0 (min n end)

-- |The bars a regeneration of @len@ bars from bar @s@ covers in an @n@-bar
-- progression, as (bars regenerated, last bar), wrap-aware. The count is
-- held to 1..n: a regeneration replaces bars and never changes how many
-- there are.
regenRange :: Int -> Int -> Int -> (Int, Int)
regenRange n s len =
  let size = max 1 (min n len)
  in (size, ((s - 1 + size - 1) `mod` n) + 1)

-- |Fuse (interleave) two progressions
fuseProgression :: Progression -> Progression -> Progression
fuseProgression (Progression a) (Progression b) =
  Progression (interleaveSeq a b)

-- |Element-agnostic core of 'fuseProgression' (alternating merge, longer
-- tail appended), shared with the provenance sequence.
interleaveSeq :: Seq.Seq a -> Seq.Seq a -> Seq.Seq a
interleaveSeq a b = Seq.fromList (go (toList a) (toList b))
  where
    go [] ys = ys
    go xs [] = xs
    go (x:xs) (y:ys) = x : y : go xs ys

-- |Transpose a progression by n semitones
transposeProgression :: Int -> Progression -> Progression
transposeProgression n (Progression sq) =
  Progression $ fmap (transposeCadenceState n) sq

-- |Helper: transpose a CadenceState, re-inferring spelling from new pitches
transposeCadenceState :: Int -> CadenceState -> CadenceState
transposeCadenceState n (CadenceState cad root _oldSpelling) =
  let pc = pitchClass root
      newRootPC = pc + mkPitchClass n
      tones = map unPitchClass $ cadenceIntervals cad
      absolutePitches = map (\t -> (t + unPitchClass newRootPC) `mod` 12) tones
      newSpelling = inferSpelling absolutePitches
      newRoot = enharmonicFunc newSpelling newRootPC
  in CadenceState cad newRoot newSpelling

-- |Expand a progression by repeating it n times
expandProgression :: Int -> Progression -> Progression
expandProgression n prog
  | n <= 0 = mempty
  | otherwise = mconcat (replicate n prog)

-------------------------------------------------------------------------------
-- Splice Operations
-------------------------------------------------------------------------------

-- |Splice new chords into a progression, replacing a range (1-indexed, wrapping).
--
-- Non-wrapping (start <= end): replaces positions start..end.
-- Wrapping (start > end): replaces start..N and 1..end.
-- Fixes the movement at both seams, in the frame the progression's
-- movements are measured in: the first kept chord after the new ones, and
-- the first new chord, which was drawn from a cue that need not be the bar
-- it now follows (the last bar precedes the first).
spliceProgression :: MovementFrame -> Progression -> Int -> Int -> [CadenceState] -> Progression
spliceProgression frame (Progression sq) start end newChords =
  let n = Seq.length sq
      newSeq = Seq.fromList newChords
      entered idx p = if Seq.null newSeq then p else closeMovementAt0 frame idx p
  in if start <= end then
    -- Non-wrapping
    let prefix = Seq.take (start - 1) sq
        suffix = Seq.drop end sq
        result = prefix >< newSeq >< suffix
        jIdx = Seq.length prefix + Seq.length newSeq  -- 0-indexed position of first suffix chord
    in entered (Seq.length prefix) $
       if jIdx < Seq.length result && jIdx > 0 && not (Seq.null suffix)
       then fixMovementAt0 frame jIdx (Progression result)
       else Progression result
  else
    -- Wrapping: replaced = [start..N] ++ [1..end], kept = [end+1..start-1]
    let kept = Seq.take (start - end - 1) (Seq.drop end sq)
        headCount = n - start + 1
        newAtEnd = Seq.take headCount newSeq
        newAtStart = Seq.drop headCount newSeq
        result = newAtStart >< kept >< newAtEnd
        jIdx = Seq.length newAtStart  -- 0-indexed position of first kept chord
    in entered (Seq.length newAtStart + Seq.length kept) $
       if jIdx < Seq.length result && jIdx > 0 && not (Seq.null kept)
       then fixMovementAt0 frame jIdx (Progression result)
       else Progression result

-- |Fix the movement at a 1-indexed position by recomputing it from the
-- bar before, in the given frame.
fixMovementAt :: MovementFrame -> Int -> Progression -> Progression
fixMovementAt frame pos = fixMovementAt0 frame (pos - 1)

-- |Internal: fix movement at 0-indexed position.
fixMovementAt0 :: MovementFrame -> Int -> Progression -> Progression
fixMovementAt0 frame idx (Progression sq)
  | Seq.null sq || idx <= 0 || idx >= Seq.length sq = Progression sq
  | otherwise = Progression (Seq.adjust' (arrivingFrom frame (Seq.index sq (idx - 1))) idx sq)

-- |Internal: fix movement at a 0-indexed position from the bar that
-- precedes it in the loop, so the first bar is measured from the last.
closeMovementAt0 :: MovementFrame -> Int -> Progression -> Progression
closeMovementAt0 frame idx (Progression sq)
  | n < 2 || idx < 0 || idx >= n = Progression sq
  | otherwise = Progression (Seq.adjust' (arrivingFrom frame (Seq.index sq ((idx - 1) `mod` n))) idx sq)
  where n = Seq.length sq

-- |A bar with its movement measured from the bar it follows.
arrivingFrom :: MovementFrame -> CadenceState -> CadenceState -> CadenceState
arrivingFrom frame prevCS currCS =
  currCS { stateCadence = (stateCadence currCS) { cadenceMovement = movementBetween frame prevCS currCS } }

-------------------------------------------------------------------------------
-- Display Helpers
-------------------------------------------------------------------------------

-- |Show a chord using the given enharmonic function.
-- Ported from legacy MusicData.hs showTriad
-- Maps the chord to a human-readable string representation with
-- proper enharmonic spelling (e.g., "C maj" or "F# min\/A")
showTriad :: (PitchClass -> NoteName) -> Chord -> String
showTriad f (Chord noteName functionality _)
    -- Root position sus4
    | "sus4" `List.isInfixOf` functionality && not (any (`List.isInfixOf` functionality) ["_1stInv", "_2ndInv"]) =
      show (f $ pitchClass noteName) ++ " " ++ functionality
    -- 1st inversion major: C maj\/E (3rd in bass = root + 4 semitones)
    | all (`List.isInfixOf` functionality) ["_1stInv", "maj"] =
      show (f $ pitchClass noteName) ++ " " ++ takeWhile Char.isAlphaNum functionality
      ++ "/" ++ show (f (pitchClass noteName + P 4))
    -- 1st inversion minor: A min\/C (3rd in bass = root + 3 semitones)
    | all (`List.isInfixOf` functionality) ["_1stInv", "min"] =
      show (f $ pitchClass noteName) ++ " " ++ takeWhile Char.isAlphaNum functionality
      ++ "/" ++ show (f (pitchClass noteName + P 3))
    -- 1st inversion dim (3rd in bass = root + 3 semitones)
    | all (`List.isInfixOf` functionality) ["_1stInv", "dim"] =
      show (f $ pitchClass noteName) ++ " " ++ takeWhile Char.isAlphaNum functionality ++
      "/" ++ show (f (pitchClass noteName + P 3))
    -- 2nd inversion maj\/min (5th in bass = root + 7 semitones)
    | "_2ndInv" `List.isInfixOf` functionality && any (`List.isInfixOf` functionality) ["maj", "min"] =
      show (f $ pitchClass noteName) ++ " " ++
      takeWhile Char.isAlphaNum functionality ++ "/" ++ show (f (pitchClass noteName + P 7))
    -- 2nd inversion dim (5th in bass = root + 6 semitones for diminished)
    | "_2ndInv" `List.isInfixOf` functionality && "dim" `List.isInfixOf` functionality =
      show (f $ pitchClass noteName) ++ " " ++
      takeWhile Char.isAlphaNum functionality ++ "/" ++ show (f (pitchClass noteName + P 6))
    -- Root position (default)
    | otherwise = show (f $ pitchClass noteName) ++ " " ++ functionality

-- |Cardinality-dispatching display for a 'CadenceState'. The display seam
-- for every printed chord name (grid, scoreboard, traces, cue messages):
--
--   * <= 3 intervals — the triad path ('fromCadenceState' \/ 'showTriad'),
--     byte-identical to the historical behaviour, including inversion
--     detection and slash-chord rendering. All corpus-generated cadences
--     have exactly 3 intervals, so this arm covers all `gen`/`genP` output.
--     A jazz triad that inversion detection would root elsewhere
--     ('J.soundingRoot') prints under its stored name: @C m+@, not
--     @Ab maj\/C@.
--   * 4-6 intervals — root name + the stored 'cadenceFunctionality'
--     (populated by 'toFunctionalityChord' at construction). Recomputed
--     only when the stored name is empty (legacy chroma states). No
--     inversion vocabulary exists for extended harmonies.
--   * 7 intervals — mode classification pinned at the state's root
--     ('Harmonic.Rules.Types.Scale.classifyModeAt'), falling back to the chord namer when the set
--     doesn't classify.
--
-- Never reduces pitch content: replaces the old path that forced every
-- state through @toTriad'@s most-consonant reduction before naming.
showHarmony :: (PitchClass -> NoteName) -> CadenceState -> String
showHarmony f cs@(CadenceState cad root _)
  | n <= 3 && J.soundingRoot cs /= unPitchClass (pitchClass (chordNoteName triad)) = chordName
  | n <= 3 = showTriad f triad
  | n == 7 =
      case Sc.classifyModeAt rootInt absPCs of
        Just (Sc.Mode q (P r)) ->
          show (f (mkPitchClass r)) ++ " " ++ Sc.showModeQuality q
        Nothing -> chordName
  | otherwise = chordName
  where
    triad   = fromCadenceState cs
    ivs     = cadenceIntervals cad
    n       = length ivs
    rootInt = unPitchClass (pitchClass root)
    absPCs  = map (+ pitchClass root) ivs
    storedF = cadenceFunctionality cad
    fn | null storedF = toFunctionalityChord ivs
       | otherwise    = storedF
    -- Jazz slash structures render in CHART convention: true root name +
    -- quality, slash + bass note name ("Bb 7/Ab", not "Ab 7/b7" — the
    -- stored anchor convention stays in the graph keys and traces, where
    -- it IS the address). 'J.parseSlashName' is the exact inverse over
    -- the closed corpus vocabulary, so only names the jazz namer wrote
    -- can rewrite — a classical "sus2/4no5" fails its degree-label
    -- membership and prints as stored. Both note names go through the
    -- caller's enharmonic function, so key spelling holds.
    chordName = case J.parseSlashName (T.pack fn) of
      Just (quality, d) | d /= 0 ->
        show (f (pitchClass root + P d)) ++ " " ++ T.unpack quality
          ++ "/" ++ show (f (pitchClass root))
      _ -> show (f (pitchClass root)) ++ " " ++ fn