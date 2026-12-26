-- |
-- Module      : Harmonic.Interface.Tidal.UtilsSpec
-- Description : Tests for the Tidal helper utilities (mono', over)
module Harmonic.Interface.Tidal.UtilsSpec (spec) where

import Test.Hspec
import Harmonic.Interface.Tidal.Utils (mono', retrig, over)
import Harmonic.Interface.Tidal.Instruments (pad, padbank)
import qualified Data.Map.Strict as Map
import GHC.Float (float2Double)
import Sound.Tidal.Context
  (Pattern, Time, ArcF(..), Arc, queryArc, wholeOrPart, eventHasOnset, value, stack, slow, Value(VF, VN))

spec :: Spec
spec = describe "mono' (latest-note priority monophony)" $ do
  let spans :: Time -> Pattern Int -> [(Time, Time, Int)]
      spans to p = [ (start w, stop w, value e)
                   | e <- queryArc p (Arc 0 to), eventHasOnset e, let w = wholeOrPart e ]

  it "truncates the earlier event at the next onset and keeps the later intact" $
    spans 1 (mono' (stack ["0", "~ 1"])) `shouldBe` [(0, 1/2, 0), (1/2, 1, 1)]

  it "keeps only the first of simultaneous onsets" $
    spans 1 (mono' (stack ["0", "1"])) `shouldBe` [(0, 1, 0)]

  it "leaves non-overlapping events untouched" $
    spans 1 (mono' "0 1 2 3") `shouldBe` [(0, 1/4, 0), (1/4, 1/2, 1), (1/2, 3/4, 2), (3/4, 1, 3)]

  it "truncates across cycle boundaries (lookahead)" $
    spans 2 (mono' (stack [slow 2 "0", "~ ~ ~ 1"]))
      `shouldBe` [(0, 3/4, 0), (3/4, 1, 1), (7/4, 2, 1)]

  it "retrig is mono'" $
    spans 1 (retrig (stack ["0", "~ 1"])) `shouldBe` spans 1 (mono' (stack ["0", "~ 1"]))

  describe "pad (MPC misc-sample pad, ch 12)" $ do
    let num v = case v of { VF x -> Just x; VN x -> Just (realToFrac x); _ -> Nothing }
        evs = [ value e | e <- queryArc (pad 1) (Arc 0 1), eventHasOnset e ]
    it "is pad 1 = MIDI 36 (note -24), channel 12, sustain 0.1, one per cycle" $
      case evs of
        [vm] -> do
          (Map.lookup "note" vm >>= num) `shouldBe` Just (-24)
          (Map.lookup "midichan" vm >>= num) `shouldBe` Just 11
          (Map.lookup "sustain" vm >>= num) `shouldBe` Just 0.1
        _ -> expectationFailure ("expected one onset per cycle, got " ++ show (length evs))

    it "padbank n b counts banks as sets of sixteen: padbank 1 3 = pad 33 = MIDI 68, padbank 16 1 = pad 16" $ do
      let noteOf pat = [ Map.lookup "note" (value e) >>= num | e <- queryArc pat (Arc 0 1), eventHasOnset e ]
      noteOf (padbank 1 3) `shouldBe` noteOf (pad 33)
      noteOf (padbank 1 3) `shouldBe` [Just 8]
      noteOf (padbank 16 1) `shouldBe` noteOf (pad 16)

  describe "over (a list under a 0-1 control)" $ do
    -- a control's value as it arrives: single precision, widened
    let sent :: Int -> Int -> Double
        sent i n = float2Double (fromIntegral i / fromIntegral n)
        at x xs = [ value e | e <- queryArc (over (pure x) xs) (Arc 0 1) ]
    it "a button sending n tenths or n eighths picks element n" $ do
      [ at (sent i 10) [0 .. 9 :: Int] | i <- [0 .. 9] ] `shouldBe` map pure [0 .. 9]
      [ at (sent i 8)  [0 .. 7 :: Int] | i <- [0 .. 7] ] `shouldBe` map pure [0 .. 7]
    it "1 picks the last element" $
      at 1 [0 .. 9 :: Int] `shouldBe` [9]
    it "a knob still divides its sweep evenly" $
      map (\x -> at x ['a', 'b', 'c']) [0, 0.33, 0.34, 0.66, 0.67, 0.99] `shouldBe` map pure ['a', 'a', 'b', 'b', 'c', 'c']
