-- |
-- Module      : Harmonic.Interface.Tidal.DisplaySpec
-- Description : Pins the display time-unit doctrine (unprimed = bars, primed = seconds)
module Harmonic.Interface.Tidal.DisplaySpec (spec) where

import Test.Hspec
import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as Pitch
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Interface.Tidal.Form
import Harmonic.Interface.Tidal.Display
import qualified Data.Sequence as Seq
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Sound.Tidal.Context

spec :: Spec
spec = describe "display feed: unprimed = bars, primed = seconds" $ do
  let cs   = H.CadenceState (H.Cadence "maj" H.Unison (map Pitch.mkPitchClass [0,4,7])) Pitch.C H.FlatSpelling
      prog = PC.fromProgression $ P.Progression $ Seq.fromList [cs, cs]
      -- 120 bpm (cps 2), 32-bar form: loop = 128 cycles = 64 seconds
      kin  = formK 120 [rh 1 0 0 prog, rh 17 1 1 prog, rh 33 0 0 prog]
      k    = (kin, pure 1 :: Pattern Int)
      num v = case v of { VF x -> Just x; VN x -> Just (realToFrac x); _ -> Nothing }
      ccAt arc n p = [ v | e <- queryArc p arc, eventHasOnset e
                   , (Map.lookup "ctlNum" (value e) >>= num) == Just n
                   , Just v <- [Map.lookup "control" (value e) >>= num] ]
      cc = ccAt (Arc 0 1)

  it "displayClock broadcasts the loop length in BARS (CC 115 low byte = 32)" $
    cc 115 (displayClock k) `shouldBe` [32]

  it "displayClock' broadcasts the loop length in SECONDS (CC 115 low byte = 64)" $
    cc 115 (displayClock' k) `shouldBe` [64]

  it "the bar counter reads the musical bar (1 in the first bar), as rh and mark number it" $
    take 1 (cc 118 (displayClock k)) `shouldBe` [1]

  it "the seconds counter reads seconds elapsed (0 in the first second), as at and mark' take them" $
    take 1 (cc 118 (displayClock' k)) `shouldBe` [0]

  it "both counters are blank (0) in bar 0, the negative cycles runSync opens on" $ do
    take 1 (ccAt (Arc (-2) (-1)) 118 (displayClock k)) `shouldBe` [0]
    take 1 (ccAt (Arc (-2) (-1)) 118 (displayClock' k)) `shouldBe` [0]

  it "both counters wrap with the form: the second pass opens on bar 1 and second 0" $ do
    -- cycle 130 is two cycles (one second) into the second pass
    take 1 (ccAt (Arc 130 131) 118 (displayClock k)) `shouldBe` [1]
    take 1 (ccAt (Arc 130 131) 118 (displayClock' k)) `shouldBe` [1]

  it "CC 113 flashes the selection at each chord onset, held to 8, and blanks it an eighth of a cycle on" $ do
    let flashes p = sortOn fst
          [ (start (wholeOrPart e), v) | e <- queryArc p (Arc 0 1), eventHasOnset e
          , (Map.lookup "ctlNum" (value e) >>= num) == Just 113
          , Just v <- [Map.lookup "control" (value e) >>= num] ]
    flashes (displayClock k) `shouldBe` [(1/64, 1), (9/64, 0)]
    flashes (displayClock' (kin, pure 9)) `shouldBe` [(1/64, 8), (9/64, 0)]
