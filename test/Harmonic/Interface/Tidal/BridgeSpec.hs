-- |
-- Module      : Harmonic.Interface.Tidal.BridgeSpec
-- Description : Tests for TidalCycles interface patterns
--
-- Validates the Bridge module:
--   * Modulo wrap behavior for pattern indices
--   * Voice extraction functions (flow)
--   * Pattern-based lookup functions
--   * Patterned chord selection (arrange, arrange')
--   * Chord selection helpers (warp, rep, lookupChordAt)

module Harmonic.Interface.Tidal.BridgeSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as Pitch
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import Harmonic.Interface.Tidal.Bridge
import Harmonic.Interface.Tidal.Form (Kinetics(..), IK, isolate, isolate')
import qualified Harmonic.Interface.Tidal.Arranger as A
import qualified Harmonic.Evaluation.Analysis.KeyArea as KA
import qualified Data.Sequence as Seq
import qualified Data.Map.Strict as Map
import Data.List (nub, nubBy, sort)
import Sound.Tidal.Context

-------------------------------------------------------------------------------
-- Test Fixtures (Using Phase B types)
-------------------------------------------------------------------------------

-- |Helper: create a CadenceState for testing
-- Intervals should be in zero-form (first pitch = 0)
-- e.g., major = [0,4,7], minor = [0,3,7]
mkCadenceState :: Pitch.NoteName -> String -> [Integer] -> H.CadenceState
mkCadenceState rootNote func intervals =
  let pcs = map (Pitch.mkPitchClass . fromIntegral) (take 3 intervals)
      cadence = H.Cadence func H.Unison pcs
  in H.CadenceState cadence rootNote H.FlatSpelling

-- |Create a simple test progression with known chords
-- C major -> G major -> F major -> C major (4 chords)
-- Using zero-form intervals: major = [0,4,7]
testProgression :: P.Progression
testProgression =
  P.Progression $ Seq.fromList
    [ mkCadenceState Pitch.C "maj" [0, 4, 7]    -- C major (C=0, E=4, G=7)
    , mkCadenceState Pitch.G "maj" [0, 4, 7]    -- G major (G=0, B=4, D=7 -> 7,11,2 after transpose)
    , mkCadenceState Pitch.F "maj" [0, 4, 7]    -- F major (F=0, A=4, C=7 -> 5,9,0 after transpose)
    , mkCadenceState Pitch.C "maj" [0, 4, 7]    -- C major
    ]

-- |Longer test progression (8 chords) for modulo tests
longerProgression :: P.Progression
longerProgression =
  P.Progression $ Seq.fromList
    [ mkCadenceState Pitch.C "maj" [0, 4, 7]
    , mkCadenceState Pitch.D "min" [0, 3, 7]
    , mkCadenceState Pitch.E "min" [0, 3, 7]
    , mkCadenceState Pitch.F "maj" [0, 4, 7]
    , mkCadenceState Pitch.G "maj" [0, 4, 7]
    , mkCadenceState Pitch.A "min" [0, 3, 7]
    , mkCadenceState Pitch.B "dim" [0, 3, 6]
    , mkCadenceState Pitch.C "maj" [0, 4, 7]
    ]

-- |Create a pass-through Kinetics for testing: kSignal=1, kDynamic=1, constant progression
testKinetics :: P.Progression -> Kinetics
testKinetics prog = Kinetics (pure 1.0) (pure 1.0) (pure (PC.fromProgression prog)) [(PC.fromProgression prog)] 0 0 0 0 (const True) (pure 0) (sig id) silence

-------------------------------------------------------------------------------
-- Helpers: extract onset events from ControlPattern
-------------------------------------------------------------------------------

-- |Extract (onset-time, note-value) pairs from a ControlPattern over an Arc.
queryOnsets :: ControlPattern -> Arc -> [(Rational, Double)]
queryOnsets pat arc =
  [ (start (part ev), noteVal)
  | ev <- queryArc pat arc
  , isOnset ev
  , Just noteVal <- [extractNote (value ev)]
  ]
  where
    isOnset ev = case whole ev of
      Just w  -> start w == start (part ev)
      Nothing -> False
    extractNote vm = case Map.lookup "note" vm of
      Just (VN n) -> Just (unNote n)
      Just (VF v) -> Just v
      _           -> Nothing

-- |Count onset events in a time range.
onsetCount :: ControlPattern -> Arc -> Int
onsetCount pat arc = length (queryOnsets pat arc)

-- |Extract just the note values (Doubles) from onsets.
onsetNotes :: ControlPattern -> Arc -> [Double]
onsetNotes pat arc = map snd (queryOnsets pat arc)

-- |Count all events (including continuations) with note values.
eventCount :: ControlPattern -> Arc -> Int
eventCount pat arc = length
  [ ()
  | ev <- queryArc pat arc
  , Just _ <- [extractNoteVal (value ev)]
  ]
  where
    extractNoteVal vm = case Map.lookup "note" vm of
      Just (VN n) -> Just (unNote n)
      Just (VF v) -> Just v
      _           -> Nothing

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "Voice Functions" $ do

    describe "flow (full harmony, voice-led)" $ do
      it "returns one list per chord" $ do
        let voicings = A.flow testProgression
        length voicings `shouldBe` 4

      it "each voicing contains all pitch classes" $
        -- C, G, F and C major
        map (sort . nub . map (`mod` 12)) (A.flow testProgression)
          `shouldBe` [[0,4,7], [2,7,11], [0,5,9], [0,4,7]]

  describe "progLength" $ do

    it "returns correct length for 4-chord progression" $ do
      P.progLength testProgression `shouldBe` 4

    it "returns correct length for 8-chord progression" $ do
      P.progLength longerProgression `shouldBe` 8

  describe "lookupChord" $ do

    it "returns correct chord at index 0" $ do
      let chord = lookupChord (PC.fromProgression testProgression) 0
          pitches = H.chordIntervals chord
      pitches `shouldBe` [0, 4, 7]

    it "returns correct chord at index 2" $ do
      let chord = lookupChord (PC.fromProgression testProgression) 2
          pitches = H.chordIntervals chord
      pitches `shouldBe` [5, 9, 0]

    describe "Modulo wrap behavior" $ do
      it "index 4 wraps to index 0 (4 mod 4 = 0)" $ do
        let chord0 = lookupChord (PC.fromProgression testProgression) 0
            chord4 = lookupChord (PC.fromProgression testProgression) 4
        chord0 `shouldBe` chord4

      it "index 6 wraps to index 2 (6 mod 4 = 2)" $ do
        let chord2 = lookupChord (PC.fromProgression testProgression) 2
            chord6 = lookupChord (PC.fromProgression testProgression) 6
        chord2 `shouldBe` chord6

      it "negative indices wrap correctly" $ do
        let chord3 = lookupChord (PC.fromProgression testProgression) 3
            chordNeg1 = lookupChord (PC.fromProgression testProgression) (-1)
        chord3 `shouldBe` chordNeg1

      it "large indices wrap correctly" $ do
        let chord0 = lookupChord (PC.fromProgression testProgression) 0
            chord100 = lookupChord (PC.fromProgression testProgression) 100
        chord0 `shouldBe` chord100

  describe "extract" $ do

    it "returns CadenceState directly (no Maybe wrapper)" $ do
      A.extract 1 (PC.fromProgression testProgression) `seq` True `shouldBe` True

    it "index 1 returns first chord" $ do
      let cs1 = A.extract 1 (PC.fromProgression testProgression)
          cs5 = A.extract 5 (PC.fromProgression testProgression)
      cs1 `shouldBe` cs5

    it "wraps around modulo progression length" $ do
      let cs2 = A.extract 2 (PC.fromProgression testProgression)
          cs6 = A.extract 6 (PC.fromProgression testProgression)
      cs2 `shouldBe` cs6

  describe "arrange (onset-join)" $ do

    it "produces events from a simple chord pattern" $ do
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          result = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id
                     [parseBP_E "[0 1 2 3]"]
      onsetCount result (Arc 0 1) `shouldSatisfy` (> 0)

    it "a bar with no pitch content emits nothing instead of indexing [] on the audio thread" $ do
      let chordSel = parseBP_E "[1 2 3]/4" :: Pattern Int
          pcE = A.fromChords [[0,4,7], [], [5,9,0]]
          kinE = Kinetics (pure 1.0) (pure 1.0) (pure pcE) [pcE] 0 0 0 0 (const True) (pure 0) (sig id) silence
          result = arrange (0,1) (kinE, chordSel) (-24,24) T A.lite id
                     [parseBP_E "[0 1 2]"]
          -- three chords over four cycles: the empty one holds 4/3 to 8/3
          emptyBar = Arc (4/3) (8/3)
      onsetCount result (Arc 0 (4/3)) `shouldSatisfy` (> 0)
      onsetCount result emptyBar `shouldBe` 0
      onsetCount result (Arc (8/3) 4) `shouldSatisfy` (> 0)

    it "returns silence for empty progression" $ do
      let emptyProg = P.Progression Seq.empty
          chordSel = parseBP_E "1" :: Pattern Int
          result = arrange (0,1) (testKinetics emptyProg, chordSel) (-24,24) T A.flow id
                     [parseBP_E "[0 1 2]"]
      onsetCount result (Arc 0 1) `shouldBe` 0

    it "full pattern plays for every chord (no alternation)" $ do
      let chordSel = parseBP_E "[1 2]/2" :: Pattern Int
          pat = parseBP_E "[0 1 2 3]" :: Pattern Int
          result = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id [pat]
          cycle0 = onsetNotes result (Arc 0 1)
          cycle1 = onsetNotes result (Arc 1 2)
      length cycle0 `shouldBe` length cycle1

    it "sustained note does not re-trigger at chord boundary" $ do
      let chordSel = parseBP_E "[1 2]" :: Pattern Int
          pat = parseBP_E "0" :: Pattern Int
          result = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id [pat]
      onsetCount result (Arc 0 1) `shouldBe` 1

    it "events fall within expected cycle range" $ do
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          result = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id
                     [parseBP_E "[0 1 2 3]"]
          onsets = queryOnsets result (Arc 0 1)
      all (\(t, _) -> t >= 0 && t < 1) onsets `shouldBe` True

    it "AABA form [1 1 2 1]/4 produces correct chord repetition" $ do
      let chordSel = parseBP_E "[1 1 2 1]/4" :: Pattern Int
          result = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id
                     [parseBP_E "0"]
          onsets = onsetNotes result (Arc 0 4)
      length onsets `shouldBe` 4
      (onsets !! 0) `shouldBe` (onsets !! 1)
      (onsets !! 0) `shouldBe` (onsets !! 3)

    it "extends into higher octaves like toScale (index >= scale length)" $ do
      let chordSel = parseBP_E "1" :: Pattern Int
          result = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id
                     [parseBP_E "[0 1 2 3]"]
          notes = onsetNotes result (Arc 0 1)
      length notes `shouldBe` 4
      (notes !! 3) `shouldSatisfy` (> (notes !! 2))

    it "chord indices wrap modulo progression length" $ do
      let chordSel = parseBP_E "[5 6 7 8]/4" :: Pattern Int
          result1 = arrange (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id
                      [parseBP_E "0"]
          chordSel2 = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          result2 = arrange (0,1) (testKinetics testProgression, chordSel2) (-24,24) T A.flow id
                      [parseBP_E "0"]
      onsetNotes result1 (Arc 0 4) `shouldBe` onsetNotes result2 (Arc 0 4)

  describe "arrange' (squeeze)" $ do

    it "produces events from a simple chord pattern" $ do
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          result = arrange' (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id
                     [parseBP_E "[0 1 2 3]"]
      onsetCount result (Arc 0 1) `shouldSatisfy` (> 0)

    it "each chord slot gets the full pattern" $ do
      let chordSel = parseBP_E "[1 2]/2" :: Pattern Int
          pat = parseBP_E "[0 1 2 3]" :: Pattern Int
          result = arrange' (0,1) (testKinetics testProgression, chordSel) (-24,24) T A.flow id [pat]
          cycle0 = onsetNotes result (Arc 0 1)
          cycle1 = onsetNotes result (Arc 1 2)
      length cycle0 `shouldBe` length cycle1

    it "returns silence for empty progression" $ do
      let emptyProg = P.Progression Seq.empty
          chordSel = parseBP_E "1" :: Pattern Int
          result = arrange' (0,1) (testKinetics emptyProg, chordSel) (-24,24) T A.flow id
                     [parseBP_E "[0 1 2]"]
      onsetCount result (Arc 0 1) `shouldBe` 0

  describe "strataModeFlow (key-signature voicing for non-triad layers)" $ do

    -- Synthetic 5-PC strata fixture: each bar has 5 cadence intervals.
    -- Bar roots / chroma chosen to mimic genP output (strata II → strata X
    -- → strata VI walking through D-major-related strata).
    let mk5 rootNote ints =
          let pcs = map (Pitch.mkPitchClass . fromIntegral) (ints :: [Int])
          in H.CadenceState (H.Cadence "" H.Unison pcs) rootNote H.FlatSpelling
        strataFixture = P.Progression $ Seq.fromList
          [ mk5 Pitch.D  [0, 2, 4, 7, 11]   -- strata II rooted on D
          , mk5 Pitch.D  [0, 4, 5, 8, 11]   -- strata X rooted on D
          , mk5 Pitch.D  [0, 1, 2, 5, 9]    -- strata VI rooted on D
          , mk5 Pitch.D  [0, 2, 4, 7, 11]   -- back to strata II
          ]
        modeFixture = P.Progression $ Seq.fromList
          [ mk5 Pitch.D  [0, 2, 4, 5, 7, 9, 11]   -- D Major mode (7 PCs)
          , mk5 Pitch.D  [0, 1, 4, 5, 7, 9, 10]   -- D Harm Major
          , mk5 Pitch.D  [0, 2, 4, 5, 7, 9, 11]
          , mk5 Pitch.D  [0, 1, 4, 5, 7, 9, 10]
          ]

    it "produces 5 voices per bar for a 5-PC strata progression" $ do
      let voicings = A.strataModeFlow strataFixture
      length voicings `shouldBe` 4
      mapM_ (\v -> length v `shouldBe` 5) voicings

    it "produces 7 voices per bar for a 7-PC mode progression" $ do
      let voicings = A.strataModeFlow modeFixture
      length voicings `shouldBe` 4
      mapM_ (\v -> length v `shouldBe` 7) voicings

    it "every bar has all-distinct MIDIs (no duplicate voices, bijective assignment)" $ do
      let strataVs = A.strataModeFlow strataFixture
          modeVs   = A.strataModeFlow modeFixture
          allDistinct v = length v == length (nub v)
      mapM_ (\v -> allDistinct v `shouldBe` True) strataVs
      mapM_ (\v -> allDistinct v `shouldBe` True) modeVs

    it "every PC of the strata is reachable via pattern indices [0..4]" $ do
      let strataVs = A.strataModeFlow strataFixture
          -- For each bar, the 5 voicing slots cover 5 distinct PCs (mod 12)
          -- which equals the cardinality of the bar's chroma.
          pcsPerBar = map (nub . map (`mod` 12)) strataVs
      mapM_ (\pcs -> length pcs `shouldBe` 5) pcsPerBar

    it "every PC of the mode is reachable via pattern indices [0..6]" $ do
      let modeVs = A.strataModeFlow modeFixture
          pcsPerBar = map (nub . map (`mod` 12)) modeVs
      mapM_ (\pcs -> length pcs `shouldBe` 7) pcsPerBar

    it "every bar's voicing is sorted ascending (pattern increment ⇔ pitch ascend)" $ do
      let strataVs = A.strataModeFlow strataFixture
          modeVs   = A.strataModeFlow modeFixture
          ascending v = v == sort v
      mapM_ (\v -> ascending v `shouldBe` True) strataVs
      mapM_ (\v -> ascending v `shouldBe` True) modeVs

    it "voice 0 max step is bounded by 6 semitones across bar transitions" $ do
      let voicings = A.strataModeFlow strataFixture
          v0s = map head voicings
          steps = zipWith (\a b -> abs (b - a)) v0s (tail v0s)
      all (<= 6) steps `shouldBe` True

    it "every voice's max step is bounded by 6 semitones (key-signature smoothness)" $ do
      let voicings = A.strataModeFlow strataFixture
          n = length (head voicings)
          stepsPerVoice = [ [ abs (voicings!!(i+1)!!v - voicings!!i!!v)
                            | i <- [0 .. length voicings - 2] ]
                          | v <- [0 .. n - 1] ]
      all (all (<= 6)) stepsPerVoice `shouldBe` True

    it "bar 0 matches legacy flow on the same non-triad input (initialCompact reuse)" $ do
      let smf = A.strataModeFlow strataFixture
          fl  = A.flow strataFixture
      head smf `shouldBe` head fl

    -- Root-motion lattice pins: pattern indices must track their lattice
    -- slot (grounded on bar 0, inflected by accidental), NOT each bar's
    -- root. The pre-lattice engine rebuilt every bar's stack from its own
    -- root, so degree 0 over C Dorian | F Mixolydian | B Aeolian played
    -- C-F-B; the lattice plays C-C-C#.

    it "diatonic root motion: degree 0 pedals then inflects, never jumps to the bar root" $ do
      let modes = P.Progression $ Seq.fromList
            [ mk5 Pitch.C [0, 2, 3, 5, 7, 9, 10]   -- C Dorian   (Bb-major form)
            , mk5 Pitch.F [0, 2, 4, 5, 7, 9, 10]   -- F Mixolydian (same form)
            , mk5 Pitch.B [0, 2, 3, 5, 7, 8, 10]   -- B Aeolian  (D-major form)
            ]
          voicings = A.strataModeFlow modes
          deg0PCs  = map ((`mod` 12) . head) voicings
      -- F Mixolydian shares C Dorian's PC set: bar 2 pedals bar 1 exactly.
      voicings !! 1 `shouldBe` head voicings
      -- B Aeolian inflects the C slot upward to C# (global min-cost beats
      -- the bar root B, which the old engine played here).
      deg0PCs `shouldBe` [0, 0, 1]

    it "pentatonic root motion: the whole lattice inflects consistently, no root jump" $ do
      let pentas = P.Progression $ Seq.fromList
            [ mk5 Pitch.Eb [0, 2, 4, 7, 9]         -- Eb F G Bb C
            , mk5 Pitch.Eb [0, 2, 4, 7, 9]
            , mk5 Pitch.D  [0, 2, 4, 7, 9]         -- D E F# A B (down a semitone)
            ]
          voicings = A.strataModeFlow pentas
      -- Static bars pedal exactly.
      voicings !! 1 `shouldBe` head voicings
      -- The shifted pentatonic eases every slot down one semitone —
      -- uniform accidental inflection, not a rebuild from the new root.
      voicings !! 2 `shouldBe` map (subtract 1) (head voicings)

    it "arrange ... S A.flow ... and arrange ... S A.lite ... yield identical events over genP-style 5-PC layer" $ do
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          pcS = PC.ProgressionContext strataFixture strataFixture strataFixture
                  (Just Seq.empty) PC.FStrata
          kin = Kinetics (pure 1.0) (pure 1.0) (pure pcS) [pcS] 0 0 0 0 (const True) (pure 0) (sig id) silence
          aFlow = arrange (0,1) (kin, chordSel) (-24,24) S A.flow id [parseBP_E "[0 1 2 3 4]"]
          aLite = arrange (0,1) (kin, chordSel) (-24,24) S A.lite id [parseBP_E "[0 1 2 3 4]"]
      onsetNotes aFlow (Arc 0 1) `shouldBe` onsetNotes aLite (Arc 0 1)

    it "arrange ... T ... over a genP-style ProgressionContext is unaffected by the override" $ do
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          tProg = testProgression  -- 3-PC triads
          pcT = PC.ProgressionContext tProg strataFixture modeFixture
                  (Just Seq.empty) PC.FStrata
          kin = Kinetics (pure 1.0) (pure 1.0) (pure pcT) [pcT] 0 0 0 0 (const True) (pure 0) (sig id) silence
          aT  = arrange (0,1) (kin, chordSel) (-24,24) T A.flow id [parseBP_E "[0 1 2]"]
          aT' = arrange (0,1) (testKinetics tProg, chordSel) (-24,24) T A.flow id [parseBP_E "[0 1 2]"]
      onsetNotes aT (Arc 0 1) `shouldBe` onsetNotes aT' (Arc 0 1)

    it "S layer with 3-PC duplicated triad (raw hand-built context) falls through to user's voiceFunc" $ do
      -- Raw fromProgression (no chordscale) duplicates the triad layer
      -- across S/M, so arrange ... S flow ... should produce the same
      -- events as arrange ... T flow ...
      -- (both use user's flow on the same 3-PC Progression).
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          kin = testKinetics testProgression  -- gen-style: all layers identical
          aS  = arrange (0,1) (kin, chordSel) (-24,24) S A.flow id [parseBP_E "[0 1 2]"]
          aT  = arrange (0,1) (kin, chordSel) (-24,24) T A.flow id [parseBP_E "[0 1 2]"]
      onsetNotes aS (Arc 0 1) `shouldBe` onsetNotes aT (Arc 0 1)

  describe "isolate / isolate' (a launcher-wide degree range carried in k)" $ do
    let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
        k        = (testKinetics testProgression, chordSel)
        line kk r pat = onsetNotes (arrange (0,1) kk r T A.flow id [parseBP_E pat]) (Arc 0 2)

    it "isolate keeps lo..hi inclusive, exactly as a line's own range" $
      line (isolate (0,1) k) (-24,24) "0 1 2 3" `shouldBe` line k (0,1) "0 1 2 3"

    it "isolate' keeps only the degrees outside lo..hi" $
      line (isolate' (0,1) k) (-24,24) "0 1 2 3" `shouldBe` line k (2,3) "0 1 2 3"

    it "intersects with the line's own range" $
      line (isolate (0,2) k) (1,3) "0 1 2 3" `shouldBe` line k (1,2) "0 1 2 3"

    it "composes" $
      line (isolate (0,3) (isolate' (1,1) k)) (-24,24) "0 1 2 3" `shouldBe` line k (-24,24) "0 ~ 2 3"

    it "leaves harmonicState (kmap) whole" $
      [ value e | e <- queryArc (harmonicState T (isolate (0,0) k)) (Arc 0 2) ]
        `shouldBe` [ value e | e <- queryArc (harmonicState T k) (Arc 0 2) ]

  describe "combination selectors through layerForVoicing (per family)" $ do
    let mk5' rootNote ints =
          let pcs = map (Pitch.mkPitchClass . fromIntegral) (ints :: [Int])
          in H.CadenceState (H.Cadence "" H.Unison pcs) rootNote H.FlatSpelling
        strataFx = P.Progression $ Seq.fromList
          [ mk5' Pitch.D [0, 2, 4, 7, 11], mk5' Pitch.D [0, 4, 5, 8, 11]
          , mk5' Pitch.D [0, 1, 2, 5, 9],  mk5' Pitch.D [0, 2, 4, 7, 11] ]
        modeFx = P.Progression $ Seq.fromList
          [ mk5' Pitch.D [0, 2, 4, 5, 7, 9, 11], mk5' Pitch.D [0, 2, 4, 5, 7, 9, 11]
          , mk5' Pitch.D [0, 2, 4, 5, 7, 9, 11], mk5' Pitch.D [0, 2, 4, 5, 7, 9, 11] ]
        pcS = PC.ProgressionContext testProgression strataFx modeFx
                (Just Seq.empty) PC.FStrata

    it "genP-shaped contexts route every non-T selector to the chroma engine" $
      map (\sel -> fst (layerForVoicing sel pcS))
          [T, S, M, TS, TM, SM, TSM, PT]
        `shouldBe` [False, True, True, True, True, True, True, True]

    it "duplicated-layer contexts route every selector to the user VoiceFunction" $ do
      let pcT = PC.fromProgression testProgression
      map (\sel -> fst (layerForVoicing sel pcT))
          [T, S, M, TS, TM, SM, TSM, PT]
        `shouldBe` replicate 8 False

    it "chordscale-derived contexts route non-T selectors to the chroma engine" $ do
      let pcD = KA.chordscale (PC.fromProgression testProgression)
      map (\sel -> fst (layerForVoicing sel pcD))
          [T, S, M, TS, TM, SM, TSM, PT]
        `shouldBe` [False, True, True, True, True, True, True, True]

    it "a bar-substituted derived context demotes to the user VoiceFunction" $ do
      -- liftPCSubst maps the same edit over all three layers, so the mode
      -- layer picks up a triadic bar; the mixed cardinality must fail the
      -- all-bars-chroma check and fall back to ordinary voicing.
      let pcD  = KA.chordscale (PC.fromProgression testProgression)
          swap0 (P.Progression sq) = P.Progression
            (Seq.update 0 (mk5' Pitch.C [0, 4, 7]) sq)
          pcD' = PC.liftPCSubst swap0 pcD
      map (\sel -> fst (layerForVoicing sel pcD'))
          [T, S, M, TS, TM, SM, TSM, PT]
        `shouldBe` replicate 8 False

    it "genE-shaped contexts (distinct triad layers) never chroma-route" $ do
      let sFx = P.Progression $ Seq.fromList
            [ mk5' Pitch.A [0, 3, 7], mk5' Pitch.A [0, 4, 7]
            , mk5' Pitch.A [0, 3, 7], mk5' Pitch.A [0, 4, 7] ]
          pcE = PC.ProgressionContext testProgression sFx sFx Nothing PC.FPoly
      map (\sel -> fst (layerForVoicing sel pcE))
          [T, S, M, TS, TM, SM, TSM, PT]
        `shouldBe` replicate 8 False

    it "arrange with a combination selector plays (genP TSM through the chroma engine)" $ do
      let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
          kin = Kinetics (pure 1.0) (pure 1.0) (pure pcS) [pcS] 0 0 0 0 (const True) (pure 0) (sig id) silence
          aC  = arrange (0,1) (kin, chordSel) (-24,24) TSM A.flow id [parseBP_E "[0 1 2 3]"]
      length (onsetNotes aC (Arc 0 1)) `shouldSatisfy` (> 0)

  describe "lookupChordAt" $ do

    it "returns chord index at a given time" $ do
      let chordPat = parseBP_E "[0 1 2 3]" :: Pattern Int
      lookupChordAt 0 chordPat `shouldBe` Just 0
      lookupChordAt (3/8) chordPat `shouldBe` Just 1
      lookupChordAt (5/8) chordPat `shouldBe` Just 2
      lookupChordAt (7/8) chordPat `shouldBe` Just 3

    it "selects no chord in a rest" $ do
      lookupChordAt 0 silence `shouldBe` Nothing
      map (\t -> lookupChordAt t (warp "[1 ~ 3 ~]/4")) [2, 6, 10, 14] `shouldBe` [Just 1, Nothing, Just 3, Nothing]

    it "reads a selection that a control drives where the control stands" $ do
      let chordPat = cI 0 "bar"
          st v = Map.fromList [("bar", VI v)]
      lookupChordAt 0 chordPat `shouldBe` Just 0
      lookupChordWith (st 3) 0 chordPat `shouldBe` Just 3

    it "a line's notes follow a control-driven selection" $ do
      let chordPat = cI 1 "bar"
          scales   = ([[0, 4, 7], [2, 5, 9]], 2) :: ([[Note]], Int)
          notesAt v = [ value e | e <- query (degreeLookup scales chordPat (parseBP_E "0 1")) (State (Arc 0 1) (Map.fromList [("bar", VI v)])) ]
      notesAt 1 `shouldBe` [0, 4]
      notesAt 2 `shouldBe` [2, 5]

    it "a line plays nothing in a rest of the selection" $ do
      let scales  = ([[0, 4, 7], [2, 5, 9]], 2) :: ([[Note]], Int)
          sel     = warp "[2 ~ 1 ~]/4"
          line    = degreeLookup scales sel (parseBP_E "0 1")
          onsetsIn a b = [ (start w, value e) | e <- queryArc line (Arc a b), Just w <- [whole e], start w == start (part e) ]
      onsetsIn 0 1 `shouldBe` [(0, 2), (1 / 2, 5)]
      onsetsIn 4 8 `shouldBe` []
      onsetsIn 8 9 `shouldBe` [(8, 0), (17 / 2, 4)]
      onsetsIn 12 16 `shouldBe` []

    it "arrange and arrange' are silent in the same bars" $ do
      let k   = (testKinetics testProgression, warp "[2 ~ 1 %]/4")
          bars pat = sort (nub [ floor (t / 4) :: Int | (t, _) <- queryOnsets pat (Arc 0 16) ])
      bars (arrange  (0,1) k (-9,9) T A.flow id [parseBP_E "0 1 2 3"]) `shouldBe` [0, 2, 3]
      bars (arrange' (0,1) k (-9,9) T A.flow id [parseBP_E "0 1 2 3"]) `shouldBe` [0, 2, 3]

  describe "warp" $ do

    it "parses a mininotation string into a Pattern Int" $ do
      let r = warp "[1 2 3 4]/4"
      lookupChordAt 2 r `shouldBe` Just 1
      lookupChordAt 6 r `shouldBe` Just 2

    let barsOf r = map (\t -> lookupChordAt t r) [2, 6, 10, 14]

    it "reads % as the bar before it again" $ do
      barsOf (warp "[1 % 3 %]/4") `shouldBe` [Just 1, Just 1, Just 3, Just 3]
      barsOf (warp "[1 % % 4]/4") `shouldBe` [Just 1, Just 1, Just 1, Just 4]

    it "reads % after a rest as a rest, and % at the head of a loop as the loop's last bar" $ do
      barsOf (warp "[1 ~ % 2]/4") `shouldBe` [Just 1, Nothing, Nothing, Just 2]
      barsOf (warp "[% 2 3 4]/4") `shouldBe` [Just 4, Just 2, Just 3, Just 4]
      barsOf (warp "[% % % %]/4") `shouldBe` [Nothing, Nothing, Nothing, Nothing]

    it "reads % by time, inside whatever the notation nests" $ do
      barsOf (warp "[1 <% 3>]/2") `shouldBe` [Just 1, Just 1, Just 1, Just 3]
      barsOf (warp "[2 %!3]/4") `shouldBe` [Just 2, Just 2, Just 2, Just 2]

    it "a % event is a bar of its own, not the bar before held on" $ do
      [ (start w, stop w) | e <- queryArc (warp "[1 %]/2") (Arc 0 8), Just w <- [whole e] ]
        `shouldBe` [(0, 4), (4, 8)]
      -- after a bar three times its length it still begins where it stands
      [ (start w, stop w, value e) | e <- queryArc (warp "[1@3 %]/4") (Arc 0 16), Just w <- [whole e] ]
        `shouldBe` [(0, 12, 1), (12, 16, 1)]

    it "repeats the whole of a divided bar" $
      [ (start w, stop w, value e) | e <- queryArc (warp "[[1 2] % 3 4]/4") (Arc 0 8), Just w <- [whole e] ]
        `shouldBe` [(0, 2, 1), (2, 4, 2), (4, 6, 1), (6, 8, 2)]

    it "holds the step before where the % is lengthened" $ do
      let vals sel = [ (start w, stop w, value e) | e <- queryArc (warp sel) (Arc 0 16), Just w <- [whole e] ]
      -- one chord held over two bars, not the two bars before again
      vals "[1 2 % _]/4" `shouldBe` [(0, 4, 1), (4, 8, 2), (8, 16, 2)]
      vals "[1 2 %@2]/4" `shouldBe` [(0, 4, 1), (4, 8, 2), (8, 16, 2)]
      [ (start w, stop w, value e) | e <- queryArc (warp "[1 %@2]/3") (Arc 0 12), Just w <- [whole e] ]
        `shouldBe` [(0, 4, 1), (4, 12, 1)]

    it "tells a % from a chord numbered 0" $
      [ (start w, value e) | e <- queryArc (warp "[0 % 3 0]/4") (Arc 0 16), Just w <- [whole e] ]
        `shouldBe` [(0, 0), (4, 0), (8, 3), (12, 0)]

    it "leaves the % of a polymeter to Tidal" $ do
      let vals r = [ (start w, stop w, value e) | e <- queryArc r (Arc 0 16), Just w <- [whole e] ]
      vals (warp "{1 2 3}%4") `shouldBe` vals (slow 4 (parseBP_E "{1 2 3}%4"))

    it "keeps every word at its own column, and a % at its own" $
      -- the editor lights the word at the column an event carries
      [ x | e <- queryArc (warp "[1 % 4 ~]/4") (Arc 0 16), ((x, _), _) <- contextPosition (Sound.Tidal.Context.context e) ]
        `shouldBe` [2, 4, 6]

  describe "rep" $ do

    it "generates sequential chord selection from progression length" $ do
      let r = rep (PC.fromProgression testProgression) 1
      lookupChordAt 2 r `shouldBe` Just 1
      lookupChordAt 6 r `shouldBe` Just 2
      lookupChordAt 10 r `shouldBe` Just 3
      lookupChordAt 14 r `shouldBe` Just 4

  -- The composite overtone series of the fixed instrument ecbc (A2 E3 G3 B3
  -- C4 — both lever positions, as the MPC keymap holds them): partials 2 3 4 5
  -- as real pitches, filtered per bar to the voiced classes, indexed 0..
  -- ascending and floor-mod looped (negatives from the top). harmonics = the
  -- same mapping restricted to one string's pitches.
  describe "composite / harmonics (composite overtone series)" $ do
    let eMaj  = A.fromChords [[4,8,11]]
        kinE  = Kinetics (pure 1.0) (pure 1.0) (pure eMaj) [eMaj] 0 0 0 0 (const True) (pure 0) (sig id) silence
        kE    = (kinE, pure 1 :: Pattern Int)
        bbMaj = A.fromChords [[10,2,5]]
        kinBb = Kinetics (pure 1.0) (pure 1.0) (pure bbMaj) [bbMaj] 0 0 0 0 (const True) (pure 0) (sig id) silence
        kBb   = (kinBb, pure 1 :: Pattern Int)
        num v = case v of { VF x -> Just x; VN x -> Just (realToFrac x); _ -> Nothing }
        onsets p = [ e | e <- queryArc p (Arc 0 4), eventHasOnset e ]
        midis p = [ round (x + 60) :: Int | e <- onsets p
                  , Just x <- [Map.lookup "note" (value e) >>= num] ]
        comp k pats     = composite (0,1) k T pats
        str  k st pats  = harmonics st (0,1) k T pats

    it "partialOffset places partials 2..5 at +12 +19 +24 +28" $
      map partialOffset [2,3,4,5] `shouldBe` [12,19,24,28]

    it "stringPitches: A2 sounds 57 64 69 73; the C lever string 72 79 84 88" $ do
      stringPitches (Pitch.A,2) `shouldBe` [57,64,69,73]
      stringPitches (Pitch.C,4) `shouldBe` [72,79,84,88]

    it "ecbc is both lever positions; its composite series is the keymap" $ do
      ecbc `shouldBe` [(Pitch.A,2),(Pitch.E,3),(Pitch.G,3),(Pitch.B,3),(Pitch.C,4)]
      compositeSeries ecbc `shouldBe` [57,64,67,69,71,72,73,74,76,78,79,80,83,84,87,88]

    it "ints index the bar's viable series from the bottom (E major: 64 71 76 80 83 88)" $
      nub (sort (midis (comp kE ["0 1 2 3 4 5"]))) `shouldBe` [64,71,76,80,83,88]

    it "negative ints come from the top down" $
      midis (comp kE ["-1 -2 -3"]) `shouldBe` concat (replicate 4 [88,83,80])

    it "loops: 6 wraps to 0, -8 wraps to 4, a one-tone bar answers every int" $ do
      nub (midis (comp kE ["6"]))  `shouldBe` [64]
      nub (midis (comp kE ["-8"])) `shouldBe` [83]
      nub (midis (comp kBb ["0 1 2 -1"])) `shouldBe` [74]     -- Bb major: only D (74) on the instrument

    it "a string block keeps the same ints but sounds only its own pitches" $ do
      nub (midis (str kE Pitch.E ["0 1 2 3"])) `shouldBe` [64,71,76,80]
      onsets (str kE Pitch.E ["4 5"]) `shouldBe` []           -- 83, 88 are not on the E string: silent, not remapped
      nub (midis (str kE Pitch.A ["0 1 2 3 4 5"])) `shouldBe` [64]
      length (onsets (str kE Pitch.A ["0 1 2 3 4 5"])) `shouldBe` 4
      nub (midis (str kE Pitch.G ["0 1 2 3 4 5"])) `shouldBe` [83]
      nub (midis (str kE Pitch.C ["0 1 2 3 4 5"])) `shouldBe` [88]  -- lever position isolated

    it "enharmonic string names are the same string" $
      midis (str kBb Pitch.A' ["0"]) `shouldBe` midis (str kBb Pitch.Bb ["0"])

    it "tones the instrument cannot reach are left out (Bb major sounds only its D)" $
      nub (map (\e -> Map.lookup "note" (value e) >>= num) (onsets (composite (0,1) kBb T ["0 1"])))
        `shouldBe` [Just 14]

    it "a bar with no tone on the instrument rests" $ do
      -- E major, then Bb and F: neither class is in the composite series
      let two  = A.fromChords [[4,8,11], [10,5]]
          kTwo = (Kinetics (pure 1.0) (pure 1.0) (pure two) [two] 0 0 0 0 (const True) (pure 0) (sig id) silence, "[1 2]/8" :: Pattern Int)
          heardIn a b p = [ e | e <- queryArc p (Arc a b), eventHasOnset e ]
      heardIn 0 4 (composite (0,1) kTwo T ["0 1 2 3"]) `shouldSatisfy` (not . null)
      heardIn 4 8 (composite (0,1) kTwo T ["0 1 2 3"]) `shouldBe` []

    it "composite is polyphonic; a string is mono (latest-note) within itself" $ do
      length (onsets (comp kE ["0", "1"])) `shouldBe` 8
      length (onsets (str kE Pitch.E ["0", "1"])) `shouldBe` 4

    it "overtoneTable names the sources in thesis numbering" $
      overtoneTable [4,8,11] `shouldBe`
        [ (0, 64, [(Pitch.A,2),(Pitch.E,1)])
        , (1, 71, [(Pitch.E,2),(Pitch.B,1)])
        , (2, 76, [(Pitch.E,1)])
        , (3, 80, [(Pitch.E,3)])
        , (4, 83, [(Pitch.G,3),(Pitch.B,1)])
        , (5, 88, [(Pitch.C,3)]) ]

    it "emits no control-change traffic" $
      [ () | e <- onsets (comp kE ["0 1"]), Map.member "ctlNum" (value e) ] `shouldBe` []

  describe "harmonicState (pitch-class stream for an external note-mapper)" $ do

    let chordSel = parseBP_E "[1 2 3 4]/4" :: Pattern Int
        mk7 rootNote ints =
          H.CadenceState (H.Cadence "" H.Unison (map (Pitch.mkPitchClass . fromIntegral) (ints :: [Int]))) rootNote H.FlatSpelling
        modeProg = P.Progression $ Seq.fromList (replicate 4 (mk7 Pitch.D [0, 2, 4, 5, 7, 9, 11]))  -- D major mode
        pcT = PC.ProgressionContext testProgression modeProg modeProg (Just Seq.empty) PC.FStrata
        kin = (Kinetics (pure 1.0) (pure 1.0) (pure pcT) [pcT] 0 0 0 0 (const True) (pure 0) (sig id) silence, chordSel)
        num v = case v of { VF x -> Just x; VN x -> Just (realToFrac (unNote x)); VI x -> Just (fromIntegral x); _ -> Nothing }
        pcsIn lyr b = sort (nub [ round (n + 60) - 108 :: Int
                                | e <- queryArc (harmonicState lyr kin) (Arc (b + 1/4) (b + 3/4))
                                , Just n <- [Map.lookup "note" (value e) >>= num] ])

    it "holds each chord's pitch classes as MIDI 108-119, chord by chord" $ do
      pcsIn T 0 `shouldBe` [0, 4, 7]     -- C major (MIDI 108, 112, 115)
      pcsIn T 1 `shouldBe` [2, 7, 11]    -- G major

    it "sends on MIDI channel 10 (midichan 9), held to the chord boundary" $ do
      let evs = queryArc (harmonicState T kin) (Arc 0 1)
      nub [ Map.lookup "midichan" (value e) >>= num | e <- evs ] `shouldBe` [Just 9]
      nub [ fmap (\w -> stop w - start w) (whole e) | e <- evs ] `shouldBe` [Just 1]

    it "carries a whole mode for the M layer" $
      pcsIn M 0 `shouldBe` [1, 2, 4, 6, 7, 9, 11]   -- D major mode

    it "sends each pitch class once per chord" $ do
      let onsets = [ e | e <- queryArc (harmonicState T kin) (Arc 0 2), eventHasOnset e ]
      length onsets `shouldBe` 6                     -- the second and third chords, three notes each
      length (nubBy (\x y -> whole x == whole y && value x == value y) onsets) `shouldBe` 6

    it "sends each set 7/64 of a cycle ahead of its chord" $
      sort (nub [ start w | e <- queryArc (harmonicState T kin) (Arc 0 2)
                          , eventHasOnset e, Just w <- [whole e] ])
        `shouldBe` [1 - 7/64, 2 - 7/64]
