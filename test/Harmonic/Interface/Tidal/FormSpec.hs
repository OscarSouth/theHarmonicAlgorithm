-- |
-- Module      : Harmonic.Interface.Tidal.FormSpec
-- Description : Tests for Kinetics framework (Form module)

module Harmonic.Interface.Tidal.FormSpec (spec) where

import Test.Hspec

import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as Pitch
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Interface.Tidal.Form
import qualified Data.Sequence as Seq
import qualified Data.Map.Strict as Map
import Sound.Tidal.Context
import Control.Exception (evaluate)

-------------------------------------------------------------------------------
-- Test Fixtures
-------------------------------------------------------------------------------

-- |Helper: create a CadenceState for testing
mkCadenceState :: Pitch.NoteName -> String -> [Integer] -> H.CadenceState
mkCadenceState rootNote func intervals =
  let pcs = map (Pitch.mkPitchClass . fromIntegral) (take 3 intervals)
      cadence = H.Cadence func H.Unison pcs
  in H.CadenceState cadence rootNote H.FlatSpelling

-- |Simple test progressions
testProgA :: PC.ProgressionContext
testProgA = PC.fromProgression $ P.Progression $ Seq.fromList
  [ mkCadenceState Pitch.C "maj" [0, 4, 7]
  , mkCadenceState Pitch.G "maj" [0, 4, 7]
  ]

testProgB :: PC.ProgressionContext
testProgB = PC.fromProgression $ P.Progression $ Seq.fromList
  [ mkCadenceState Pitch.F "maj" [0, 4, 7]
  , mkCadenceState Pitch.D "min" [0, 3, 7]
  ]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "FormNode construction" $ do
    it "creates node with at constructor (seconds, smooth)" $ do
      let node = at 10.0 0.5 0.8 testProgA
      fnTime node `shouldBe` Secs 10.0
      fnKinetics node `shouldBe` 0.5
      fnDynamic node `shouldBe` 0.8
      fnProg node `shouldBe` testProgA
      fnTrans node `shouldBe` Smooth

    it "time unit and transition are orthogonal across at/at'/rh/rh'" $ do
      fnTime  (rh  5 0 0 testProgA) `shouldBe` Bars 5
      fnTime  (rh' 5 0 0 testProgA) `shouldBe` Bars 5
      fnTime  (at' 4 0 0 testProgA) `shouldBe` Secs 4
      fnTrans (at  4 0 0 testProgA) `shouldBe` Smooth
      fnTrans (at' 4 0 0 testProgA) `shouldBe` Snap
      fnTrans (rh  5 0 0 testProgA) `shouldBe` Smooth
      fnTrans (rh' 5 0 0 testProgA) `shouldBe` Snap

  describe "bars (rh) vs seconds (at)" $ do
    -- rh 5 at 120bpm = 4 bars * 4 beats = 16 cycles = 8s;  at 8 (120bpm) = 8*2 = 16 cycles = 8s
    let kBar = formK 120 [at 0 0 0 testProgA, rh 5 1 1 testProgA]
        kSec = formK 120 [at 0 0 0 testProgA, at 8 1 1 testProgA]
    it "rh resolves bars to the same loop seconds as the equivalent at" $ do
      kLoopSecs kBar `shouldBe` 8
      kLoopSecs kSec `shouldBe` 8
      kCps kBar `shouldBe` kCps kSec
    it "rh and equivalent at produce identical kinetics signals" $ do
      let bar = [ value e | e <- queryArc (kSignal kBar) (Arc 0 16) ]
          sec = [ value e | e <- queryArc (kSignal kSec) (Arc 0 16) ]
      bar `shouldBe` sec

  describe "snap (') vs smooth transition" $ do
    -- 60bpm → cps 1 → span 10 cycles; sample the midpoint (cycle 5..6)
    let midVals kin = [ value e | e <- queryArc (kSignal kin) (Arc 5 6) ]
    it "smooth ramps toward the next node" $ do
      let k = formK 60 [at 0 0.0 0.0 testProgA, at 10 1.0 1.0 testProgA]
      midVals k `shouldSatisfy` all (> 0.3)
    it "snap holds the start value until the next node" $ do
      let k = formK 60 [at' 0 0.0 0.0 testProgA, at 10 1.0 1.0 testProgA]
      midVals k `shouldSatisfy` all (\v -> abs v < 1e-9)

  describe "display invariants (kLoopSecs / kCps)" $ do
    it "seconds form keeps kLoopSecs = last node seconds (unchanged)" $ do
      let k = formK 90 [at 0 0 0 testProgA, at 148 0 0 testProgA]
      kLoopSecs k `shouldBe` 148
      kCps k `shouldBe` 1.5
    it "single-node form stays atemporal (kLoopSecs 0)" $ do
      kLoopSecs (formK 90 [at 0 0.7 0.9 testProgA]) `shouldBe` 0

  describe "section boundaries fall on the beat" $ do
    -- 124 bpm: 60 seconds is 124 cycles, which floating point reads as
    -- 124.00000000000001. A boundary that late leaves the onset of the
    -- note on that beat inside the section before.
    let k124 = formK 124 [at' 0 0.2 0.2 testProgA, at' 60 0.8 0.8 testProgB, at 120 0 0 testProgA]
        valueOn pat c = [ value e | e <- queryArc pat (Arc c (c + 1 / 1000000000000)) ]

    it "the form is exactly 248 cycles long" $
      kLoopCycles k124 `shouldBe` 248

    it "the event on the boundary beat reads the new section" $ do
      valueOn (kProg k124) 124 `shouldBe` [testProgB]
      valueOn (kRow k124) 124 `shouldBe` [1]
      valueOn (kSignal k124) 124 `shouldBe` [0.8]
      -- and the form turns over on its last beat
      valueOn (kProg k124) 248 `shouldBe` [testProgA]

    it "holds at tempos whose beat length is not exact in binary" $
      mapM_ (\bpm ->
               let k = formK bpm [at' 0 0 0 testProgA, at' 30 0 0 testProgB, at' 90 0 0 testProgA, at 120 0 0 testProgA]
                   beat secs = toRational secs * toRational bpm / 60
               in map (valueOn (kRow k) . beat) [30 :: Double, 90] `shouldBe` [[1], [2]])
            [66, 92, 124, 137]

    it "a cue in seconds lands on the same instant as the section it marks" $ do
      let starts = [ start w | e <- queryArc (mark' 60 (k124, pure 0) [pure (1 :: Int)]) (Arc 0 248)
                             , Just w <- [whole e] ]
      starts `shouldBe` [124]

  describe "Single-state form" $ do
    it "single node produces constant kinetics signal" $ do
      let k = formK 90 [at 0 0.7 0.9 testProgA]
          -- Query the signal: should be constant 0.7
          evs = queryArc (kSignal k) (Arc 0 1)
      -- All events should have value 0.7
      all (\e -> abs (value e - 0.7) < 0.001) evs `shouldBe` True

    it "single node produces constant dynamic signal" $ do
      let k = formK 90 [at 0 0.7 0.9 testProgA]
          evs = queryArc (kDynamic k) (Arc 0 1)
      all (\e -> abs (value e - 0.9) < 0.001) evs `shouldBe` True

    it "single node produces constant progression" $ do
      let k = formK 90 [at 0 0.7 0.9 testProgA]
          evs = queryArc (kProg k) (Arc 0 1)
      all (\e -> value e == testProgA) evs `shouldBe` True

  describe "empty and disordered forms (audio-thread totality)" $ do
    it "formK [] yields queryable silence, not a crash on first query" $ do
      let k = formK 120 []
      queryArc (kSignal k) (Arc 0 4) `shouldBe` []
      queryArc (kProg k) (Arc 0 4) `shouldBe` []
      kProgs k `shouldBe` []

    it "out-of-order nodes are sorted by time (no negative-width segments)" $ do
      let ordered  = formK 60 [at 0 0.1 1 testProgA, at 16 0.5 1 testProgA, at 30 0.9 1 testProgA]
          shuffled = formK 60 [at 0 0.1 1 testProgA, at 30 0.9 1 testProgA, at 16 0.5 1 testProgA]
          sig k = map value (queryArc (kSignal k) (Arc 0 30))
      sig shuffled `shouldBe` sig ordered

    it "a form whose first node is late holds that node's values until it" $ do
      -- 60 bpm: nodes at cycles 8, 16 and 24
      let k = formK 60 [at' 8 0.2 0.3 testProgB, at' 16 0.8 0.9 testProgA, at 24 0 0 testProgA]
          vals sig c = map value (queryArc sig (Arc c (c + 1/1000)))
      vals (kSignal k)  2  `shouldBe` [0.2]
      vals (kDynamic k) 2  `shouldBe` [0.3]
      vals (kProg k)    2  `shouldBe` [testProgB]
      vals (kSignal k)  9  `shouldBe` [0.2]
      vals (kSignal k)  17 `shouldBe` [0.8]
      vals (kProg k)    17 `shouldBe` [testProgA]
      kLoopCycles k `shouldBe` 24

    it "two late nodes keep their own span" $ do
      let k = formK 60 [at' 8 0.2 0 testProgA, at 16 1 0 testProgA]
          vals c = map value (queryArc (kSignal k) (Arc c (c + 1/1000)))
      (vals 4, vals 12) `shouldBe` ([0.2], [0.2])
      map whole (queryArc (kSignal k) (Arc 12 (12 + 1/1000))) `shouldBe` [Just (Arc 8 16)]

    it "kProgs lists each distinct progression once" $ do
      let k = formK 120 [at 0 0 0 testProgA, at 10 1 1 testProgA]
      kProgs k `shouldBe` [testProgA]

  describe "ki (range gating)" $ do
    it "passes events when signal in range" $ do
      let kin = Kinetics (pure 0.5) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence
          ik = (kin, parseBP_E "1" :: Pattern Int) :: IK
          result = ki (0.3, 0.7) ik (note "0")
          evs = queryArc result (Arc 0 1)
      length evs `shouldSatisfy` (> 0)

    it "blocks events when signal outside range" $ do
      let kin = Kinetics (pure 0.5) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence
          ik = (kin, parseBP_E "1" :: Pattern Int) :: IK
          result = ki (0.6, 0.9) ik (note "0")
          evs = queryArc result (Arc 0 1)
      length evs `shouldBe` 0

    let ikAt x = (Kinetics (pure x) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence, parseBP_E "1" :: Pattern Int) :: IK
        sounds band x = not (null (queryArc (ki band (ikAt x) (note "0")) (Arc 0 1)))

    it "includes its lower bound" $
      sounds (0.5, 0.7) 0.5 `shouldBe` True

    it "excludes its upper bound below 1" $
      sounds (0.3, 0.5) 0.5 `shouldBe` False

    it "a band reaching 1 includes 1" $
      sounds (0.7, 1) 1.0 `shouldBe` True

    it "bands that meet never both pass: the value belongs to the upper band" $
      [ (sounds (0, x) x, sounds (x, 1) x) | x <- [0.2, 0.35, 0.5, 0.7] ]
        `shouldBe` replicate 4 (False, True)

    it "inBand agrees with ki" $
      [ inBand (0.35, 0.7) x | x <- [0.34, 0.35, 0.69, 0.7] ] `shouldBe` [False, True, True, False]

  describe "slate" $ do
    it "activates patterns when in range" $ do
      let kin = Kinetics (pure 0.8) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence
          ik = (kin, parseBP_E "1" :: Pattern Int) :: IK
          result = slate (0.5, 1.0) ik [note "0", note "1"]
          evs = queryArc result (Arc 0 1)
      length evs `shouldSatisfy` (> 0)

    it "blocks patterns when outside range" $ do
      let kin = Kinetics (pure 0.2) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence
          ik = (kin, parseBP_E "1" :: Pattern Int) :: IK
          result = slate (0.5, 1.0) ik [note "0", note "1"]
          evs = queryArc result (Arc 0 1)
      length evs `shouldBe` 0

  describe "kinPick" $ do
    let ikAt x = (Kinetics (pure x) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence, pure 1 :: Pattern Int) :: IK
        picked n x = map value (queryArc (kinPick (ikAt x) (map pure [0 .. n - 1])) (Arc 0 1)) :: [Int]

    it "hands a shared edge to the upper window, as the kinetics bands do" $ do
      map (picked 2) [0, 0.49, 0.5, 1] `shouldBe` [[0], [0], [1], [1]]
      map (picked 3) [1/3, 2/3, 1] `shouldBe` [[1], [2], [2]]

    it "plays exactly one pattern at every value in [0, 1], and none outside" $ do
      [ (n, x) | n <- [1 .. 7], x <- map (/ 420) [0 .. 420], length (picked n x) /= 1 ] `shouldBe` []
      map (picked 4) [-0.01, 1.01] `shouldBe` [[], []]

  describe "withForm" $ do
    it "applies function using progression from kinetics" $ do
      let kin = Kinetics (pure 1.0) (pure 1.0) (pure testProgA) [testProgA] 0 0 0 0 (const True) (pure 0) (sig id) silence
          ik = (kin, parseBP_E "1" :: Pattern Int) :: IK
          result = withForm ik (\_ -> note "42")
          evs = queryArc result (Arc 0 1)
      length evs `shouldSatisfy` (> 0)

  describe "Form realization (multi-node)" $ do
    it "formK produces kinetics from multi-node form" $ do
      let nodes = [at 0 0.0 0.0 testProgA, at 10.0 1.0 1.0 testProgA]
          k = formK 90 nodes
          evs = queryArc (kSignal k) (Arc 0 (1/1000))
      -- the ramp from 0 has barely begun
      map value evs `shouldSatisfy` (not . null)
      map value evs `shouldSatisfy` all (\v -> v >= 0 && v < 0.01)

    it "discrete signal holds progression value" $ do
      let nodes = [at 0 0.0 0.0 testProgA, at 10.0 1.0 1.0 testProgB]
          k = formK 90 nodes
          -- Query near start: should have testProgA
          evs = queryArc (kProg k) (Arc 0 1)
      all (\e -> value e == testProgA) evs `shouldBe` True

    it "kRow names the row in play as written, each held across its segment" $ do
      let k = formK 60 [rh 9 0 0 testProgA, rh 1 0 0 testProgA, rh 17 0 0 testProgB, rh 25 0 0 testProgA]
          rowAt c = map (\e -> (value e, whole e)) (queryArc (kRow k) (Arc c (c + 1/1000)))
      rowAt 0  `shouldBe` [(1, Just (Arc 0 32))]
      rowAt 40 `shouldBe` [(0, Just (Arc 32 64))]
      rowAt 64 `shouldBe` [(2, Just (Arc 64 96))]
      rowAt 96 `shouldBe` [(1, Just (Arc 96 128))]   -- the last node closes the loop

  -- mark / mark': form-relative one-shot placement. Three-node bar form at
  -- 120 bpm (cps 2): loop = 32 bars = 128 cycles.
  describe "mark (form-relative cues)" $ do
    let kin3  = formK 120 [rh 1 0 0 testProgA, rh 17 1 1 testProgA, rh 33 0 0 testProgA]
        k3    = (kin3, pure 1 :: Pattern Int)
        onsets to p = [ start (wholeOrPart e) | e <- queryArc p (Arc 0 to), eventHasOnset e ]
        one   = pure True :: Pattern Bool

    it "fires once per loop at the bar (rh numbering)" $
      onsets 256 (mark 17 k3 [one]) `shouldBe` [64, 192]

    it "numbers bars musically: bar 1 is the start of the form" $
      onsets 256 (mark 1 k3 [one]) `shouldBe` [0, 128]

    it "rejects bar 0 (bars count from 1)" $
      evaluate (length (queryArc (kSignal (formK 120 [rh 0 0 0 testProgA, rh 5 1 1 testProgA])) (Arc 0 1)))
        `shouldThrow` anyErrorCall

    it "seconds version agrees with bars at the same instant" $ do
      onsets 128 (mark' 8 k3 [one]) `shouldBe` [16]
      onsets 128 (mark' 8 k3 [one]) `shouldBe` onsets 128 (mark 5 k3 [one])

    it "markbar / marksec are synonyms; markAt is the generic" $ do
      onsets 256 (markbar 17 k3 [one]) `shouldBe` onsets 256 (mark 17 k3 [one])
      onsets 128 (marksec 8 k3 [one]) `shouldBe` onsets 128 (mark' 8 k3 [one])
      onsets 256 (markAt (Bars 17) k3 [one]) `shouldBe` onsets 256 (mark 17 k3 [one])

    it "squeezes the pattern's first cycle into the one-beat window; the list is stacked" $ do
      onsets 128 (mark 5 k3 ["1 1" :: Pattern Bool]) `shouldBe` [16, 16.5]
      onsets 128 (mark 5 k3 [one, one]) `shouldBe` [16, 16]

    it "loop start fires; beyond the loop end and an empty list are silence" $ do
      onsets 256 (mark 1 k3 [one]) `shouldBe` [0, 128]
      onsets 256 (mark 41 k3 [one]) `shouldBe` []
      onsets 256 (mark 17 k3 []) `shouldBe` []

    it "is not kinetics-gated" $
      onsets 256 (mark 17 (kin3 { kSignal = pure 0 }, pure 1 :: Pattern Int) [one]) `shouldBe` [64, 192]

    it "atemporal forms: lK is silence, a single-node iK fires once at absolute cycles" $ do
      onsets 256 (mark 5 (lK (pure 1) (pure 1) testProgA (pure 1)) [one]) `shouldBe` []
      onsets 512 (mark 5 (iK 120 [rh 1 0 0 testProgA] (pure 1)) [one]) `shouldBe` [16]
