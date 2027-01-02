-- |
-- Module      : Harmonic.Core.ProgressionSpec
-- Description : Monoid laws and manipulation function tests
--
-- Validates Progression as a proper Monoid and tests the
-- macro-level manipulation functions ported from Arranger.hs

module Harmonic.Rules.Types.ProgressionSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

import Data.Foldable (toList)
import Data.List.Split (splitOn)

import Harmonic.Rules.Types.Pitch (PitchClass(..), NoteName(..), pitchClass)
import Harmonic.Rules.Types.Harmony
import Harmonic.Rules.Types.Progression

-------------------------------------------------------------------------------
-- Monoid Law Tests
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "Monoid Laws" $ do
    
    it "mempty is left identity" $ do
      let p = mkTestProgression 3
      mempty <> p `shouldBe` p
    
    it "mempty is right identity" $ do
      let p = mkTestProgression 3
      p <> mempty `shouldBe` p
    
    it "(<>) is associative" $ do
      let p1 = mkTestProgression 2
      let p2 = mkTestProgression 3
      let p3 = mkTestProgression 2
      (p1 <> p2) <> p3 `shouldBe` p1 <> (p2 <> p3)
    
  describe "Construction" $ do
    
    it "singleton creates length-1 progression" $ do
      let cs = mkTestCadenceState
      progLength (singleton cs) `shouldBe` 1
    
    it "fromCadenceStates preserves order" $ do
      let css = map mkCS ["E", "C", "G", "D", "A"]
      rootPCs (fromCadenceStates css) `shouldBe` map P [4, 0, 7, 2, 9]
    
  describe "Queries" $ do
    
    it "progLength returns correct count" $ do
      let p = mkTestProgression 7
      progLength p `shouldBe` 7
    
    it "getCadenceState returns Nothing for out-of-bounds" $ do
      let p = mkTestProgression 3
      getCadenceState p 0 `shouldBe` Nothing   -- 1-indexed, so 0 is invalid
      getCadenceState p 4 `shouldBe` Nothing   -- Only 3 elements
    
    it "getCadenceState returns Just for valid index" $ do
      let p = mkTestProgression 3
      getCadenceState p 1 `shouldSatisfy` isJust
      getCadenceState p 3 `shouldSatisfy` isJust
    
  describe "Rotation" $ do
    
    it "rotateProgression 0 is identity" $ do
      let p = mkTestProgression 5
      rotateProgression 0 p `shouldBe` p
    
    it "rotateProgression n then -n is identity" $ do
      let p = mkTestProgression 5
      rotateProgression (-2) (rotateProgression 2 p) `shouldBe` p

    it "a positive rotation moves the first bars to the end" $
      rootPCs (rotateProgression 2 (mkTestProgression 5)) `shouldBe` map P [2, 3, 4, 0, 1]

    it "a negative rotation moves the last bars to the front" $
      rootPCs (rotateProgression (-1) (mkTestProgression 5)) `shouldBe` map P [4, 0, 1, 2, 3]
    
    it "rotateProgression by length is identity" $ do
      let p = mkTestProgression 5
      rotateProgression 5 p `shouldBe` p
    
    it "rotateProgression handles empty" $ do
      rotateProgression 3 mempty `shouldBe` (mempty :: Progression)
    
  describe "Excerpt" $ do
    
    it "excerptProgression extracts bars start to end, both included" $ do
      let p = mkTestProgression 10
      rootPCs (excerptProgression 3 7 p) `shouldBe` map P [2, 3, 4, 5, 6]
    
    it "bar numbers outside the progression are held to it" $ do
      let p = mkTestProgression 8
      rootPCs (excerptProgression 0 4 p)    `shouldBe` map P [0, 1, 2, 3]
      rootPCs (excerptProgression (-2) 4 p) `shouldBe` map P [0, 1, 2, 3]
      rootPCs (excerptProgression 6 20 p)   `shouldBe` map P [5, 6, 7]
      rootPCs (excerptProgression 5 5 p)    `shouldBe` map P [4]

    it "a start past the end wraps round the end of the progression" $
      rootPCs (excerptProgression 7 2 (mkTestProgression 8)) `shouldBe` map P [6, 7, 0, 1]

    it "regenRange never covers more bars than there are, nor fewer than one" $ do
      regenRange 8 3 2  `shouldBe` (2, 4)
      regenRange 8 3 4  `shouldBe` (4, 6)
      regenRange 8 7 4  `shouldBe` (4, 2)
      regenRange 8 3 20 `shouldBe` (8, 2)
      regenRange 8 3 0  `shouldBe` (1, 3)

    it "excerptProgression 1 n on length-n returns all" $ do
      let p = mkTestProgression 5
      excerptProgression 1 5 p `shouldBe` p
    
  describe "Transposition" $ do
    
    it "transposeProgression 0 keeps every root" $ do
      let p = mkTestProgression 5
      rootPCs (transposeProgression 0 p) `shouldBe` rootPCs p

    it "transposeProgression 12 preserves pitch classes" $ do
      let p = mkTestProgression 3
      rootPCs (transposeProgression 12 p) `shouldBe` rootPCs p

    it "transposeProgression moves every root by the interval, in order" $
      rootPCs (transposeProgression 7 (mkTestProgression 4)) `shouldBe` map P [7, 8, 9, 10]

    it "transposeProgression keeps each chord's intervals" $ do
      let p = mkTestProgression 4
          shapes = map (cadenceIntervals . stateCadence) . toList . unProgression
      shapes (transposeProgression 5 p) `shouldBe` shapes p
    
  describe "Expansion" $ do
    
    it "expandProgression 1 is identity" $ do
      let p = mkTestProgression 3
      expandProgression 1 p `shouldBe` p
    
    it "expandProgression 0 is mempty" $ do
      let p = mkTestProgression 3
      expandProgression 0 p `shouldBe` mempty
    
    it "expandProgression n repeats the whole progression n times" $ do
      let p = mkTestProgression 4
      rootPCs (expandProgression 3 p) `shouldBe` concat (replicate 3 (rootPCs p))
    
  describe "Fuse (Interleave)" $ do
    
    it "fusing empty with p returns p" $ do
      let p = mkTestProgression 3
      fuseProgression mempty p `shouldBe` p
    
    it "fusing p with empty returns p" $ do
      let p = mkTestProgression 3
      fuseProgression p mempty `shouldBe` p
    
    it "fusing alternates the two progressions, the first leading" $ do
      let p1 = mkTestProgression 3
          p2 = transposeProgression 6 (mkTestProgression 3)
      rootPCs (fuseProgression p1 p2) `shouldBe` map P [0, 6, 1, 7, 2, 8]

    it "fusing appends the tail of the longer progression" $ do
      let p1 = mkTestProgression 1
          p2 = transposeProgression 6 (mkTestProgression 3)
      rootPCs (fuseProgression p1 p2) `shouldBe` map P [0, 6, 7, 8]
    
  describe "showHarmony (cardinality display dispatch)" $ do

    it "names a triad state identically to the showTriad path" $ do
      let cs = initCadenceState 0 "C" [0,4,7]
          enharm = enharmonicFunc (stateSpelling cs)
      showHarmony enharm cs `shouldBe` showTriad enharm (fromCadenceState cs)

    it "names a 4-note state from its full pitch content (dominant 7th)" $ do
      let cad = Cadence (toFunctionalityChord (map P [0,4,7,10])) Unison (map P [0,4,7,10])
          cs  = CadenceState cad C SharpSpelling
          enharm = enharmonicFunc SharpSpelling
      showHarmony enharm cs `shouldBe` "C 7"

    it "names a 4-note minor seventh (Eb m7)" $ do
      let ivs = map P [0,3,7,10]
          cad = Cadence (toFunctionalityChord ivs) Unison ivs
          cs  = CadenceState cad Eb FlatSpelling
          enharm = enharmonicFunc FlatSpelling
      showHarmony enharm cs `shouldBe` "Eb m7"

    it "renders a jazz slash structure in chart convention (Bb7 over Ab)" $ do
      let ivs = map P [0,2,6,9]                 -- tones above the Ab anchor
          cad = Cadence "7/b7" Unison ivs       -- the walk's stored corpus name
          cs  = CadenceState cad Ab FlatSpelling
          enharm = enharmonicFunc FlatSpelling
      showHarmony enharm cs `shouldBe` "Bb 7/Ab"

    it "renders maj-over-its-7th in chart convention (Ab over G)" $ do
      let ivs = map P [0,1,5,8]
          cad = Cadence "maj/7" Unison ivs
          cs  = CadenceState cad G FlatSpelling
          enharm = enharmonicFunc FlatSpelling
      showHarmony enharm cs `shouldBe` "Ab maj/G"

    it "never rewrites a classical name that merely contains a slash" $ do
      let ivs = map P [0,2,5,10]
          cad = Cadence "sus2/4no5" Unison ivs  -- '/' but not a slash chord
          cs  = CadenceState cad C SharpSpelling
          enharm = enharmonicFunc SharpSpelling
      showHarmony enharm cs `shouldBe` "C sus2/4no5"

    it "recomputes the name when stored functionality is empty" $ do
      let cad = Cadence "" Unison (map P [0,3,6,10])
          cs  = CadenceState cad C SharpSpelling
          enharm = enharmonicFunc SharpSpelling
      showHarmony enharm cs `shouldBe` "C m7b5"

    it "grid Show renders a 4-note bar unreduced" $ do
      let ivs = map P [0,4,7,10]
          cad = Cadence (toFunctionalityChord ivs) Unison ivs
          p   = fromCadenceStates [CadenceState cad C SharpSpelling]
      show p `shouldContain` "C 7"

    it "grid Show writes a bar that repeats the one before as %, and names the head of each row" $ do
      let st root ivs = CadenceState (Cadence (toFunctionality (map P ivs)) Unison (map P ivs)) root SharpSpelling
          c = st C [0,4,7]; f = st F [0,4,7]; cOnE = st E [0,3,8]
          cellsOf p = [ words cell | row <- drop 1 (lines (show p))
                                   , cell <- drop 1 (filter (not . null . words) (splitOn "|" row)) ]
      cellsOf (fromCadenceStates [c, c, f, f, f, c])
        `shouldBe` [["C", "maj"], ["%"], ["F", "maj"], ["%"], ["F", "maj"], ["C", "maj"]]
      -- the same chord on another bass is another bar
      cellsOf (fromCadenceStates [c, cOnE, c]) `shouldBe` [["C", "maj"], ["C", "maj/E"], ["C", "maj"]]
      -- an empty bar is never a repeat
      show (fromCadenceStates [st C [], st C []]) `shouldNotContain` "%"

    it "grid Show prints every bar, however many" $ do
      let cad   = Cadence (toFunctionality (map P [0,4,7])) Unison (map P [0,4,7])
          bars n = fromCadenceStates (replicate n (CadenceState cad C SharpSpelling))
          count needle hay = length [ () | i <- [0 .. length hay - length needle], take (length needle) (drop i hay) == needle ]
          long  = show (bars 70)
      -- 70 bars of one chord: the head of each of the 18 rows is named, the rest repeat
      count "C maj" long `shouldBe` 18
      count "%" long `shouldBe` 52
      long `shouldContain` "\n   61   |   "
      long `shouldContain` "\n   65   |   "
      long `shouldContain` "\n   69   |   "
      -- the first rows are written as they always were
      take 13 (show (bars 8)) `shouldBe` "\n   1   ||   "
      show (bars 8) `shouldContain` "\n   5    |   "
      show (bars 404) `shouldContain` "\n   401  |   "

  describe "Splice Operations" $ do
    let mkProg notes = fromCadenceStates (map mkCS notes)

    describe "spliceProgression (non-wrapping)" $ do
      it "replaces range with same-size list (length preserved)" $ do
        let orig = mkProg ["C", "D", "E", "F", "G", "A", "B", "C"]
            new = [mkCS "Bb", mkCS "Ab", mkCS "Gb"]
            result = spliceProgression RootMotion orig 3 5 new
        progLength result `shouldBe` 8

      it "expands when more new chords than range" $ do
        let orig = mkProg ["C", "D", "E", "F"]
            new = [mkCS "A", mkCS "B", mkCS "C", mkCS "D"]
            result = spliceProgression RootMotion orig 2 3 new
        progLength result `shouldBe` 6  -- 1 prefix + 4 new + 1 suffix

      it "contracts when fewer new chords than range" $ do
        let orig = mkProg ["C", "D", "E", "F", "G", "A"]
            new = [mkCS "Bb"]
            result = spliceProgression RootMotion orig 2 5 new
        progLength result `shouldBe` 3  -- 1 prefix + 1 new + 1 suffix

      it "preserves prefix and suffix" $ do
        let orig = mkProg ["C", "E", "G", "B"]
            new = [mkCS "F", mkCS "A"]
            result = spliceProgression RootMotion orig 2 3 new
        -- Position 1 (C) and position 4 (B) should be unchanged
        fmap stateCadenceRoot (getCadenceState result 1) `shouldBe` Just C
        fmap stateCadenceRoot (getCadenceState result 4) `shouldBe` Just B

    describe "spliceProgression (wrapping)" $ do
      it "handles wrapping range" $ do
        let orig = mkProg ["C", "D", "E", "F"]
            new = [mkCS "A", mkCS "B", mkCS "G"]  -- 3 new for 3 replaced (4,1,2)
            result = spliceProgression RootMotion orig 4 2 new
        progLength result `shouldBe` 4

      it "preserves kept section in wrapping case" $ do
        let orig = mkProg ["C", "D", "E", "F"]
            new = [mkCS "A", mkCS "B", mkCS "G"]  -- replace 3,4,1
            result = spliceProgression RootMotion orig 3 1 new
        -- Kept: position 2 (D)
        fmap stateCadenceRoot (getCadenceState result 2) `shouldBe` Just D

    describe "fixMovementAt" $ do
      let movementAt i prog = fmap (cadenceMovement . stateCadence) (getCadenceState prog i)
          -- C major in first inversion: E in the bass, the root C a sixth above it
          cOverE = CadenceState (Cadence "maj_1stInv" Unison [P 0, P 3, P 8]) E FlatSpelling

      it "recomputes movement from predecessor" $ do
        let prog = fromCadenceStates [mkCS "C", mkCS "G"]
        movementAt 2 (fixMovementAt RootMotion 2 prog) `shouldBe` Just (Desc (P 5))

      it "measures an inverted bar from its root in the root frame, from its bass in the bass frame" $ do
        let prog = fromCadenceStates [cOverE, mkCS "F"]
        -- I6 to IV: the root rises a fourth while the bass rises a semitone
        movementAt 2 (fixMovementAt RootMotion 2 prog) `shouldBe` Just (Asc (P 5))
        movementAt 2 (fixMovementAt BassMotion 2 prog) `shouldBe` Just (Asc (P 1))

      it "a new chord is restamped from the bar it now follows, not the cue it was drawn from" $ do
        let orig  = mkProg ["C", "D", "F"]
            -- drawn after F#: a third down from there, a tone up from C
            drawn = CadenceState (Cadence "maj" (Desc (P 4)) [P 0, P 4, P 7]) D FlatSpelling
        movementAt 2 (spliceProgression RootMotion orig 2 2 [drawn]) `shouldBe` Just (Asc (P 2))
        -- the first bar follows the last
        movementAt 1 (spliceProgression RootMotion orig 1 1 [drawn]) `shouldBe` Just (Desc (P 3))
        -- and in a wrapping range the first new chord is the one after the kept bars
        movementAt 3 (spliceProgression RootMotion orig 3 1 [drawn, mkCS "E"]) `shouldBe` Just Unison

      it "the splice seam is restamped in the progression's frame" $ do
        let orig = mkProg ["C", "D", "F"]
            seamOf frame = movementAt 3 (spliceProgression frame orig 2 2 [cOverE])
        seamOf RootMotion `shouldBe` Just (Asc (P 5))
        seamOf BassMotion `shouldBe` Just (Asc (P 1))

-------------------------------------------------------------------------------
-- Test Helpers
-------------------------------------------------------------------------------

-- | Create a test CadenceState for testing
mkTestCadenceState :: CadenceState
mkTestCadenceState = initCadenceState 0 "C" [0,4,7]

-- | A progression of n major triads on rising semitones from C: every bar is
-- different, so a combinator that reorders, drops or repeats bars shows.
mkTestProgression :: Int -> Progression
mkTestProgression n = fromCadenceStates (map mkCS (take n (cycle chromatic)))
  where chromatic = ["C", "Db", "D", "Eb", "E", "F", "Gb", "G", "Ab", "A", "Bb", "B"]

-- | The root of every bar, in order.
rootPCs :: Progression -> [PitchClass]
rootPCs = map (pitchClass . stateCadenceRoot) . toList . unProgression

-- | Create a CadenceState with a specific root
mkCS :: String -> CadenceState
mkCS note = initCadenceState 0 note [0,4,7]

-- | Check if Maybe is Just
isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing  = False
